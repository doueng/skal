(ns skal.test-runner
  (:require [clojure.test :as t]))

(def test-nses '[skal.parse-test skal.exec-test skal.builtins-test skal.parse-property-test skal.prompt-test skal.table-test skal.width-test skal.guixenv-test skal.dirs-test skal.resume-test skal.history-test skal.parinfer-test skal.stream-test skal.complete-test skal.pager-test skal.programs-test skal.std-test skal.help-test skal.errors-test skal.keys-test skal.edit-test skal.edit-property-test skal.pipeline-property-test skal.aliases-test skal.upgrades-test skal.upgrades-property-test skal.clipboard-test skal.fuzzy-test skal.history-search-test skal.frames-test skal.sgtg2-test skal.surface-property-test skal.native-handoff-test skal.lscolors-property-test])

(defn -main [& args]
  (let [nses (if (seq args) (map symbol args) test-nses)]
    (apply require nses)
    (let [{:keys [fail error]} (apply t/run-tests nses)]
      (shutdown-agents)
      (System/exit (if (zero? (+ fail error)) 0 1)))))
