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
                 :total-rows (count rows) :scroll-row scroll-row
                 :col-x-px col-x}
         :spans (into header-spans body-spans)}))))

(defn encode-value-snapshot
  "Serialize *1, *2, *3, and optional explore state as bounded EDN (<= 4 MiB).
  Falls back to a truncated preview summary if the raw value exceeds the cap."
  [{:keys [v1 v2 v3 explore] :as snap}]
  (let [raw (pr-str {:version 1
                     :v1 v1 :v2 v2 :v3 v3
                     :explore explore
                     :table (when (and (sequential? v1) (map? (first v1)))
                              (let [sample (vec (take 100 v1))
                                    cols (vec (take 32 (table/columns sample)))]
                                {:cols (mapv #(if (keyword? %) (name %) (str %)) cols)
                                 :total (count v1)
                                 :rows (mapv (fn [m] (mapv #(table/cell % (get m %)) cols)) sample)}))})]
    (if (<= (count (.getBytes raw "UTF-8")) max-value-bytes)
      raw
      (pr-str {:version 1
               :truncated true
               :preview (subs raw 0 (min (count raw) 4096))
               :count (when (counted? v1) (count v1))}))))

(defn persist-values!
  "Publish bounded structured values to kaj (via native_value_put) or write
  atomically to `path` if provided."
  ([snap]
   (let [edn-s (encode-value-snapshot snap)]
     (when-let [f (and (find-ns 'skal.native) (resolve 'skal.native/sgtg2-put-value!))]
       (f edn-s))
     edn-s))
  ([snap path]
   (let [edn-s (persist-values! snap)]
     (when (and path (not (str/blank? path)))
       (let [tmp (str path ".tmp")]
         (spit tmp edn-s)
         (.renameTo (java.io.File. tmp) (java.io.File. path))))
     edn-s)))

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
