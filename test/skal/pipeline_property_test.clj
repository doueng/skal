(ns skal.pipeline-property-test
  "Real two-stage pipelines through skal -c, the property behind
  verify/quint/pipeline.qnt: a consumer that stops early ends the pipeline,
  whatever the producer (an endless program gets SIGPIPE or SIGTERM, an
  endless value's writer thread stops), the line's exit code is the
  consumer's, the consumer sees exactly the lines it asked for, and no
  producer is left running. Generators in skal.gens.pipeline."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [clojure.test :refer [deftest]]
            [clojure.test.check.properties :as prop]
            [skal.gens.pipeline :as g]
            [skal.pbt :as pbt]))

(def budget {:seeds [1 2 3] :trials 24 :timeout-ms 10000})

(defn render [{:keys [producer consumer]} marker]
  (str (case (first producer)
         :yes (str "yes " marker)
         :seq (str "seq " (second producer))
         :range "(range)"
         :range-n (str "(range " (second producer) ")"))
       " | "
       (case (first consumer)
         :head (str "head -n " (second consumer))
         :take (str "(take " (second consumer) ")"))))

(defn expected [{:keys [producer consumer]} marker]
  (let [k (second consumer)
        items (case (first producer)
                :yes (repeat marker)
                :seq (map str (range 1 (inc (second producer))))
                :range (map str (range))
                :range-n (map str (range (second producer))))]
    (vec (take k items))))

(def root
  "The project root, taken as the namespace loads: other tests cd the shell
  into temporary directories they then delete."
  (str (fs/absolutize ".")))

(defn run [line]
  (let [proc (p/process {:out :string :err :string :in :inherit :dir root} "snabb" "-cp" "src" "-m" "skal.main" "-c" line)
        r (deref proc (:timeout-ms budget) ::timeout)]
    (if (= r ::timeout)
      (do (p/destroy-tree proc) {:timeout true})
      {:exit (:exit r) :out (:out r) :err (:err r)})))

(defn leftovers [marker]
  (let [r (p/sh "pgrep" "-f" marker)] (remove str/blank? (str/split-lines (:out r)))))

(defn- parse-output [out]
  (let [s (str out)]
    (cond
      (= "" s) []
      (= "(empty)" (str/trim s)) []
      :else (str/split-lines s))))

(def ^:private run-seq (atom 0))

(defn check
  "The line ends in time with exit 0, prints exactly the expected lines and
  leaves no producer behind."
  [{:keys [producer consumer tag] :as case}]
  (let [marker (str "skalpbt" tag "x" (swap! run-seq inc))
        r (run (render case marker))
        want (expected case marker)
        got (parse-output (:out r))]
    (pbt/reached! [(first producer) (first consumer)])
    (pbt/reached! (zero? (second consumer)) :k-zero)
    (or (and (not (:timeout r))
             (= 0 (:exit r))
             (= want got)
             (empty? (leftovers marker)))
        (do (when (System/getenv "PBT_DEBUG")
              (binding [*out* *err*] (prn :case case :r r :want want :got got :left (leftovers marker))))
            false))))

(deftest early-end-ends-the-pipeline
  (pbt/check!
   (prop/for-all [c g/gen-case] (check c))
   {:trials (:trials budget) :max-size 40 :seeds (:seeds budget)
    :ns 'skal.pipeline-property-test
    :reach #{[:yes :head] [:yes :take] [:seq :head] [:seq :take] [:range :head] [:range-n :head] :k-zero}}))
