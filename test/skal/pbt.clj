(ns skal.pbt
  "Shared property-based testing harness: seeded replay via PBT_SEED /
  PBT_SEEDS / PBT_TRIALS / PROPS_SCALE, rich failure diagnostics with a replay
  command, and live reach assertions so dead observers and vacuous passes fail."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.test.check :as tc]))

(def ^:dynamic *reached* nil)

(defn reached!
  "Records that a property exercised label k (always returns true for convenient
  use inside `and`). With two args, records k only when pred is truthy."
  ([k]
   (when *reached* (swap! *reached* conj k))
   true)
  ([pred k]
   (when pred (reached! k))
   true))

(defn record-all!
  "Records every label in coll ks (always returns true)."
  [ks]
  (when (and *reached* (seq ks))
    (swap! *reached* into ks))
  true)

(defn- env-seeds [default-seeds]
  (cond
    (some-> (System/getenv "PBT_SEED") str/trim not-empty)
    [(parse-long (str/trim (System/getenv "PBT_SEED")))]
    (some-> (System/getenv "PBT_SEEDS") str/trim not-empty)
    (mapv (comp parse-long str/trim) (str/split (System/getenv "PBT_SEEDS") #","))
    :else (or default-seeds [1 2 3])))

(defn- env-trials [default-trials]
  (let [base (or (some-> (System/getenv "PBT_TRIALS") str/trim not-empty parse-long)
                 default-trials
                 100)
        scale (or (some-> (System/getenv "PROPS_SCALE") str/trim not-empty parse-double)
                  1.0)]
    (max 1 (long (Math/round (* base scale))))))

(defn- fmt-failure [r ns-name]
  (let [info (select-keys r [:seed :num-tests :result :fail :shrunk])
        replay (str "PBT_SEED=" (:seed r) " snabb -cp src:test -m skal.test-runner"
                    (when ns-name (str " " ns-name)))]
    (str "PBT failed: " (pr-str info) "\n  replay: " replay)))

(defn check!
  "Runs test.check property `prop` across seeds and asserts both that every
  seed passes and that every label in `:reach` (or `:expect`) was recorded."
  ([prop] (check! prop {}))
  ([prop {:keys [trials max-size seeds reach expect ns]}]
   (let [seeds (env-seeds seeds)
         trials (env-trials trials)
         max-size (or max-size 60)
         want (set (or reach expect))
         seen (atom #{})
         all-passed (atom true)]
     (binding [*reached* seen]
       (doseq [seed seeds]
         (let [r (tc/quick-check trials prop :seed seed :max-size max-size)]
           (when-not (:pass? r) (reset! all-passed false))
           (is (:pass? r) (fmt-failure r ns)))))
     (when (and @all-passed (seq want) (nil? (System/getenv "PBT_SEED")))
       (let [missing (set/difference want @seen)]
         (is (empty? missing)
             (str "PBT reach check failed — never hit: " (pr-str missing)
                  " (seen: " (pr-str @seen) ")")))))))
