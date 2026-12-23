(ns skal.sgtg2
  "Native SGTG v2 structured table layout, flicker-free prompt spans, and
  bounded *1..*3 value checkpointing for kaj/segel and the phone PWA."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [skal.table :as table]))

(def ^:const max-value-bytes (* 4 1024 1024))

(defn active?
  "True when running inside the native skal binary attached to SGTG v2 / kaj."
  []
  (boolean
   (when-let [f (and (find-ns 'skal.native) (resolve 'skal.native/sgtg2-active?))]
     (f))))

(defn table->desc
  "Convert a sequence of maps into an SGTG v2 TableDesc map plus clipped column
  TextSpan descriptors for direct GPU rendering and O(1) click-to-sort/drill."
  [rows {:keys [table-id x-px y-px w-px row-h-px header-h-px selected-row sort-col sort-desc scroll-row max-rows]
         :or {table-id 1 x-px 16.0 y-px 32.0 w-px 1200.0 row-h-px 26.0 header-h-px 30.0
              selected-row -1 sort-col -1 sort-desc false scroll-row 0 max-rows 40}}]
  (let [ms (vec (take max-rows (filter map? rows)))
        cols (vec (take 32 (table/columns ms)))
        ncols (count cols)]
    (when (pos? ncols)
      (let [col-w (/ (double w-px) ncols)
            col-x (mapv #(double (* (inc %) col-w)) (range ncols))
            vis-rows (count ms)
            h-px (+ (double header-h-px) (* vis-rows (double row-h-px)))
            header-spans
            (mapv (fn [ci k]
                    (let [cx (+ (double x-px) (* ci col-w))
                          label (str (if (keyword? k) (name k) (str k))
                                     (when (= ci sort-col) (if sort-desc " ↓" " ↑")))]
                      {:x-px (+ cx 8.0)
                       :y-px (+ (double y-px) (* 0.72 (double header-h-px)))
                       :clip-x (long cx) :clip-y (long y-px)
                       :clip-w (long col-w) :clip-h (long header-h-px)
                       :font-px 19 :face-id 5 :layer 1 :flags 0
                       :text label}))
                  (range ncols) cols)
            body-spans
            (vec
             (for [[ri m] (map-indexed vector ms)
                   [ci k] (map-indexed vector cols)
                   :let [cx (+ (double x-px) (* ci col-w))
                         ry (+ (double y-px) (double header-h-px) (* ri (double row-h-px)))
                         txt (table/cell k (get m k))]]
               {:x-px (+ cx 8.0)
                :y-px (+ ry (* 0.72 (double row-h-px)))
                :clip-x (long cx) :clip-y (long ry)
                :clip-w (long col-w) :clip-h (long row-h-px)
                :font-px 19 :face-id 0 :layer 0 :flags 1
                :text txt}))]
        {:table {:table-id table-id
                 :x-px (double x-px) :y-px (double y-px)
                 :w-px (double w-px) :h-px h-px
                 :row-h-px (double row-h-px) :header-h-px (double header-h-px)
                 :col-count ncols :vis-rows vis-rows
                 :selected-row selected-row :sort-col sort-col :sort-desc (boolean sort-desc)
                 :total-rows (if (counted? rows) (count rows) (count (take (max max-rows 1000) rows))) :scroll-row scroll-row
                 :col-x-px col-x}
         :spans (into header-spans body-spans)}))))

(defn- realized-prefix
  "The items of s already computed, at most n. Persisting must not compute
  more: the next item may block (tail -f), never end, or have side effects."
  [s n]
  (loop [s s acc []]
    (if (or (= n (count acc))
            (and (instance? clojure.lang.IPending s) (not (realized? s))))
      acc
      (if-let [q (seq s)] (recur (rest q) (conj acc (first q))) acc))))

(defn- readable-name
  "Keyword or symbol x, or its text when EDN cannot read it back: one
  (keyword \"First Name\") would make the whole file unreadable."
  [x]
  (if (or (re-matches #"[a-zA-Z][a-zA-Z0-9_-]*" (subs (str x) (if (keyword? x) 1 0)))
          (= x (try (edn/read-string (pr-str x)) (catch Exception _ nil))))
    x
    (subs (str x) (if (keyword? x) 1 0))))

(defn- sanitize-edn
  "Walks x into bounded, clojure.edn/read-string-safe data so snapshots
  never hang on infinite seqs or fail to restore on Instant/regex/ratio/fn.
  Of a lazy seq it keeps what is realized."
  ([x] (sanitize-edn x 0 (volatile! 0)))
  ([x depth nodes]
   (let [n (vswap! nodes inc)]
     (cond
       (> n 50000) "...truncated..."
       (> depth 16) (str x)
       (nil? x) nil
       (or (keyword? x) (symbol? x)) (readable-name x)
       (or (boolean? x) (char? x) (string? x)) x
       (or (integer? x) (decimal? x)) x
       (float? x) (if (or (NaN? x) (infinite? x)) (str x) x)
       (ratio? x) (double x)
       (instance? java.time.Instant x) (str x)
       (instance? java.util.regex.Pattern x) (str x)
       (map? x)
       (into {} (map (fn [[k v]]
                       [(sanitize-edn k (inc depth) nodes)
                        (sanitize-edn v (inc depth) nodes)]))
             (take 2000 x))
       (set? x)
       (into #{} (map #(sanitize-edn % (inc depth) nodes)) (take 2000 x))
       (or (vector? x) (seq? x) (sequential? x))
       (mapv #(sanitize-edn % (inc depth) nodes) (realized-prefix x 10000))
       :else (str x)))))

(defn- fit-slot
  "Keeps v if its EDN serialization fits in budget-bytes, else a bounded slice/preview."
  [v budget-bytes]
  (let [s (pr-str v)]
    (cond
      (<= (count (.getBytes s "UTF-8")) budget-bytes) v
      (string? v) (str (subs v 0 (min (count v) (max 0 (- (quot budget-bytes 4) 16)))) "…")
      (vector? v) (let [head (vec (take 20 v))]
                    (if (<= (count (.getBytes (pr-str head) "UTF-8")) budget-bytes) head nil))
      :else nil)))

(defn encode-value-snapshot
  "Serialize *1, *2, *3, and optional explore state as bounded EDN (<= 4 MiB).
  Falls back to a truncated preview summary if the raw value exceeds the cap."
  [{:keys [v1 v2 v3 explore]}]
  (let [sv1 (sanitize-edn v1)
        sv2 (sanitize-edn v2)
        sv3 (sanitize-edn v3)
        sexplore (sanitize-edn explore)
        tbl (when (and (sequential? sv1) (map? (first sv1)))
              (let [sample (vec (take 100 sv1))
                    cols (vec (take 32 (table/columns sample)))]
                {:cols (mapv #(if (keyword? %) (name %) (str %)) cols)
                 :total (if (counted? v1) (count v1) (count sv1))
                 :rows (mapv (fn [m] (mapv #(table/cell % (get m %)) cols)) sample)}))
        raw (pr-str {:version 1
                     :v1 sv1 :v2 sv2 :v3 sv3
                     :explore sexplore
                     :table tbl})]
    (if (<= (count (.getBytes raw "UTF-8")) max-value-bytes)
      raw
      (pr-str {:version 1
               :truncated true
               :v1 (fit-slot sv1 (* 256 1024))
               :v2 (fit-slot sv2 (* 256 1024))
               :v3 (fit-slot sv3 (* 256 1024))
               :preview (subs raw 0 (min (count raw) 4096))
               :count (if (counted? v1) (count v1) (when (sequential? sv1) (count sv1)))}))))

(defn values-path
  "The file kaj keeps this pane's values in, where varv's phone page reads
  them; nil outside a kaj pane."
  [env]
  (when-let [pane (some->> (get env "KAJ_PANE") (re-matches #"\d+"))]
    (str (or (not-empty (get env "XDG_STATE_HOME")) (str (get env "HOME") "/.local/state"))
         "/kaj/values/" pane ".edn")))

(defn- send-to-kaj!
  "Hands edn-s to kaj, which writes the pane's file and names it in its
  checkpoint. False without the native build or kaj's socket."
  [edn-s]
  (boolean
   (when-let [put! (and (find-ns 'skal.native) (resolve 'skal.native/sgtg2-put-value!))]
     (when-let [fd ((requiring-resolve 'skal.exec/native-fd))]
       (put! edn-s fd)))))

(defn- write-private!
  "Replaces the file at path in one step, readable by its owner alone, as kaj
  writes it: values may hold secrets."
  [path edn-s]
  (let [file (.getAbsoluteFile (java.io.File. ^String path))
        dir (.getParentFile file)
        mode #(java.nio.file.Files/setPosixFilePermissions
               (.toPath ^java.io.File %1) (java.nio.file.attribute.PosixFilePermissions/fromString %2))]
    (when-not (.isDirectory dir)
      (.mkdirs dir)
      (mode dir "rwx------"))
    (let [tmp (java.io.File/createTempFile "values" ".tmp" dir)]
      (try
        (mode tmp "rw-------")
        (spit tmp edn-s)
        (.renameTo tmp file)
        (finally (.delete tmp))))))

(defn persist-values!
  "Publishes snapshot {:v1 :v2 :v3} as bounded EDN: through kaj when it
  takes it, else straight to the file at path. Returns the EDN."
  [snap path]
  (let [edn-s (encode-value-snapshot snap)]
    (when-not (send-to-kaj! edn-s)
      (write-private! path edn-s))
    edn-s))

(defn restore-values!
  "Rehydrate *1, *2, *3 from a kaj checkpoint EDN file (skal --restore-values)."
  [path]
  (when (and path (.exists (java.io.File. path)))
    (let [data (edn/read-string (slurp path))]
      (when (map? data)
        (when-let [u (find-ns 'user)]
          (intern u '*1 (:v1 data))
          (intern u '*2 (:v2 data))
          (intern u '*3 (:v3 data)))
        data))))
