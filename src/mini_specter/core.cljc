(ns mini-specter.core)

(defprotocol Navigator
  (-get [this data next-fn])
  (-update [this data next-fn]))

(defn get* [data nav]
  (-get nav data identity))

(defn update* [data nav update-fn & args]
  (-update nav data #(apply update-fn % args)))

(defn assoc*
  ([data nav]
   (assoc* data nav nil))
  ([data nav val]
   (update* data nav (constantly val))))

(defn dissoc* [data nav]
  (assoc* data nav))

(defrecord CompNavigator [navs]
  Navigator
  (-get [_ data next-fn]
    (if (empty? navs)
      (next-fn data)
      (-get (first navs) data #(-get (->CompNavigator (rest navs)) % next-fn))))
  (-update [_ data next-fn]
    (if (empty? navs)
      (next-fn data)
      (-update (first navs) data #(-update (->CompNavigator (rest navs)) % next-fn)))))

(defn comp* [& navs] (->CompNavigator navs))

(defrecord SeqKeyNavigator [key]
  Navigator
  (-get [_ data next-fn]
    (next-fn (nth data key)))
  (-update [_ data next-fn]
    (let [val (nth data key)
          new-val (next-fn val)]
      (concat (take key data)
              (when (some? new-val) [new-val])
              (drop (inc key) data)))))

(defrecord VecKeyNavigator [key]
  Navigator
  (-get [_ data next-fn]
    (next-fn (get data key)))
  (-update [_ data next-fn]
    (let [val (get data key)
          new-val (next-fn val)]
      (if (some? new-val)
        (assoc data key new-val)
        (if (= key (dec (count data)))
          (pop data)
          (vec (concat (take key data) (drop (inc key) data))))))))

(defrecord SetKeyNavigator [key]
  Navigator
  (-get [_ data next-fn]
    (when (contains? data key)
      (next-fn key)))
  (-update [_ data next-fn]
    (if-not (contains? data key)
      data
      (let [new-key (next-fn key)]
        (cond-> (disj data key)
          (some? new-key) (conj new-key))))))

(defrecord MapKeyNavigator [key]
  Navigator
  (-get [_ data next-fn]
    (next-fn (get data key)))
  (-update [_ data next-fn]
    (let [val (get data key)
          new-val (next-fn val)]
      (if (nil? new-val)
        (dissoc data key)
        (assoc data key new-val)))))

(defn seq-key* [key] (->SeqKeyNavigator key))
(defn vec-key* [key] (->VecKeyNavigator key))
(defn set-key* [key] (->SetKeyNavigator key))
(defn map-key* [key] (->MapKeyNavigator key))

(defn key*-by-type [data key]
  (cond (vector? data) (vec-key* key)
        (set? data)    (set-key* key)
        (map? data)    (map-key* key)
        :else          (seq-key* key)))

(defrecord KeyNavigator [key]
  Navigator
  (-get [_ data next-fn]
    (-> (key*-by-type data key) (-get data next-fn)))
  (-update [_ data next-fn]
    (-> (key*-by-type data key) (-update data next-fn))))

(defn key* [key] (->KeyNavigator key))
(defn path* [& keys] (->> keys (map key*) (apply comp*)))

(deftype SeqLastNavigator []
  Navigator
  (-get [_ data next-fn]
    (next-fn (last data)))
  (-update [_ data next-fn]
    (let [val (last data)
          new-val (next-fn val)]
      (concat
       (drop-last data)
       (when (some? new-val)
         [new-val])))))

(deftype VecLastNavigator []
  Navigator
  (-get [_ data next-fn]
    (next-fn (last data)))
  (-update [_ data next-fn]
    (let [val (last data)
          new-val (next-fn data)]
      (cond-> (pop data)
        (some? new-val) (conj new-val)))))

(def seq-last* (SeqLastNavigator.))
(def vec-last* (VecLastNavigator.))

(defn last*-by-type [data]
  (if (vector? data) vec-last* seq-last*))

(defrecord LastNavigator []
  Navigator
  (-get [_ data next-fn]
    (-> (last*-by-type data) (-get data next-fn)))
  (-update [_ data next-fn]
    (-> (last*-by-type data) (-update data next-fn))))

(def last* (LastNavigator.))

(defrecord SeqSelectedNavigator [keys]
  Navigator
  (-get [_ data next-fn]
    (let [take-n (inc (apply max keys))]
      (->> data
           (take take-n)
           (keep-indexed
            (fn [k v]
              (when (contains? keys k)
                (next-fn v)))))))
  (-update [_ data next-fn]
    (let [take-n (inc (apply max keys))]
      (concat
       (->> data
            (take take-n)
            (keep-indexed
             (fn [k v]
               (cond-> v
                 (contains? keys k) next-fn))))
       (drop take-n data)))))

(defrecord VecSelectedNavigator [keys]
  Navigator
  (-get [_ data next-fn]
    (->> data
         (keep-indexed
          (fn [k v]
            (when (contains? keys k)
              (next-fn v))))))
  (-update [_ data next-fn]
    (->> data
         (keep-indexed
          (fn [k v]
            (cond-> v
              (contains? keys k) next-fn)))
         vec)))

(defrecord SetSelectedNavigator [keys]
  Navigator
  (-get [_ data next-fn]
    (->> data
         (keep
          (fn [k]
            (when (contains? keys k)
              (next-fn k))))))
  (-update [_ data next-fn]
    (->> data
         (keep
          (fn [k]
            (cond-> k
              (contains? keys k) next-fn)))
         set)))

(defrecord MapSelectedNavigator [keys]
  Navigator
  (-get [_ data next-fn]
    (->> data
         (keep
          (fn [[k v]]
            (when (contains? keys k)
              (next-fn v))))))
  (-update [_ data next-fn]
    (->> data
         (keep
          (fn [[k v]]
            (when-let [v (cond-> v
                           (contains? keys k) next-fn)]
              [k v])))
         (into {}))))

(defn seq-sel* [keys] (->SeqSelectedNavigator keys))
(defn vec-sel* [keys] (->VecSelectedNavigator keys))
(defn set-sel* [keys] (->SetSelectedNavigator keys))
(defn map-sel* [keys] (->MapSelectedNavigator keys))

(defn sel*-by-type [data keys]
  (cond (vector? data) (vec-sel* keys)
        (set? data)    (set-sel* keys)
        (map? data)    (map-sel* keys)
        :else          (seq-sel* keys)))

(defrecord SelNavigator [keys]
  Navigator
  (-get [_ data next-fn]
    (-> (sel*-by-type data keys) (-get data next-fn)))
  (-update [_ data next-fn]
    (-> (sel*-by-type data keys) (-update data next-fn))))

(defn sel* [keys] (->SelNavigator keys))

(deftype SeqNavigator []
  Navigator
  (-get [_ data next-fn]
    (->> data (keep next-fn)))
  (-update [_ data next-fn]
    (->> data (keep next-fn))))

(deftype VecNavigator []
  Navigator
  (-get [_ data next-fn]
    (->> data (keep next-fn)))
  (-update [_ data next-fn]
    (->> data (keep next-fn) vec)))

(deftype SetNavigator []
  Navigator
  (-get [_ data next-fn]
    (->> data (keep next-fn)))
  (-update [_ data next-fn]
    (->> data (keep next-fn) set)))

(deftype MapNavigator []
  Navigator
  (-get [_ data next-fn]
    (->> data (keep next-fn)))
  (-update [_ data next-fn]
    (->> data (keep next-fn) (into {}))))

(deftype KeysNavigator []
  Navigator
  (-get [_ data next-fn]
    (->> data keys (keep next-fn)))
  (-update [_ data next-fn]
    (->> data
         (keep
          (fn [[k v]]
            (when-let [k (next-fn k)]
              [k v])))
         (into {}))))

(deftype ValsNavigator []
  Navigator
  (-get [_ data next-fn]
    (->> data vals (keep next-fn)))
  (-update [_ data next-fn]
    (->> data
         (keep
          (fn [[k v]]
            (when-let [v (next-fn v)]
              [k v])))
         (into {}))))

(def seq* (SeqNavigator.))
(def vec* (VecNavigator.))
(def set* (SetNavigator.))
(def map* (MapNavigator.))
(def keys* (KeysNavigator.))
(def vals* (ValsNavigator.))

(defn all*-by-type [data]
  (cond (vector? data) vec*
        (set? data)    set*
        (map? data)    map*
        :else          seq*))

(deftype AllNavigator []
  Navigator
  (-get [_ data next-fn]
    (-> (all*-by-type data) (-get data next-fn)))
  (-update [_ data next-fn]
    (-> (all*-by-type data) (-update data next-fn))))

(def all* (AllNavigator.))

(defrecord FilterNavigator [pred]
  Navigator
  (-get [_ data next-fn]
    (when (pred data)
      (next-fn data)))
  (-update [_ data next-fn]
    (cond-> data
      (pred data) next-fn)))

(defn filter* [pred]
  (->FilterNavigator pred))

(defn remove* [pred]
  (->FilterNavigator (complement pred)))

#?(:clj
   (do
     (extend-type clojure.lang.Keyword
       Navigator
       (-get [this data next-fn]
         (-> (key* this) (-get data next-fn)))
       (-update [this data next-fn]
         (-> (key* this) (-update data next-fn))))
     (extend-type java.lang.Number
       Navigator
       (-get [this data next-fn]
         (-> (key* this) (-get data next-fn)))
       (-update [this data next-fn]
         (-> (key* this) (-update data next-fn))))
     (extend-type java.util.Set
       Navigator
       (-get [this data next-fn]
         (-> (sel* this) (-get data next-fn)))
       (-update [this data next-fn]
         (-> (sel* this) (-update data next-fn))))
     (extend-type java.util.Collection
       Navigator
       (-get [this data next-fn]
         (-> (apply comp* this) (-get data next-fn)))
       (-update [this data next-fn]
         (-> (apply comp* this) (-update data next-fn))))))
