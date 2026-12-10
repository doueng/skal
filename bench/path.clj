#!/usr/bin/env snabb
;; What looking commands up on PATH costs while typing and running (T383):
;; snabb -cp src bench/path.clj [rounds]. Microseconds per call, median of
;; rounds batches, on this shell's real PATH.
(require '[skal.state :as st]
         '[skal.programs :as programs]
         '[skal.exec :as exec]
         '[skal.complete :as complete]
         '[skal.highlight :as hl])

(def rounds (or (some-> (first *command-line-args*) parse-long) 15))

(defn us
  "Median microseconds per call of f over rounds batches of n calls."
  [n f]
  (f)
  (let [xs (sort (for [_ (range rounds)]
                   (let [t (System/nanoTime)]
                     (dotimes [_ n] (f))
                     (/ (- (System/nanoTime) t) 1000.0 n))))]
    (Math/round ^double (nth xs (quot rounds 2)))))

(def line "ls -la | grep foo | gti status")

(def cases
  [["which, a hit late on PATH (ls)" 200 #(exec/which "ls")]
   ["which, a miss (gti)" 200 #(exec/which "gti")]
   ["resolve-command of a program" 200 #(exec/resolve-command "git")]
   ["highlight a 3-stage line (per key)" 100 #(hl/spans line (count line))]
   ["command names for completion" 50 #(doall (complete/command-names))]
   ["Tab after gi" 20 #(doall (complete/candidates "gi" 2 "gi"))]
   ;; Running looks each stage's command up afresh.
   ["running: look ls up on the disk" 200 #(exec/which "ls" true)]
   ["first Tab after hash -r" 5 #(do (programs/hash-table "-r") (programs/names))]])

(println (str "PATH has " (count (re-seq #"[^:]+" (get @st/env "PATH" ""))) " directories"))
(doseq [[label n f] cases]
  (println (format "%-40s %8d us" label (us n f))))
