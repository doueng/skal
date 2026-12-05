(ns cljsh.history-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.edit :as e]
            [cljsh.editor :as editor]
            [cljsh.screen :as screen]
            [cljsh.history :as h]))

(deftest parses-jline-history-files
  (is (= ["ls" "(->> (ls)\n  (map :name))" "echo a\\b"]
         (h/parse "1795735226241:ls\n1795735226710:(->> (ls)\\n  (map :name))\n1795735226711:echo a\\\\b\n"))))

(deftest history-lines-drop-trailing-newlines
  (is (= ["rex server status" "(+ 1\n   2)"]
         (h/parse "1:rex server status\\n\n2:(+ 1\\n   2)\\n\n"))))

(deftest suggestion-never-draws-a-newline
  ;; A suggestion with a newline once moved the cursor a row the redraw did
  ;; not count, so each key left the input line behind.
  (is (nil? (editor/suggestion "ls" ["ls\n"])))
  (let [{:keys [out row rows]} (screen/render {:prompt "$ " :buf "(+ " :cur 3 :suggestion "1\n   2)" :width 80})]
    (is (not (re-find #"\n" out)))
    (is (= [0 1] [row rows]))
    (is (re-find #"1…" out))))

(deftest completion-menu-lists-each-value-once
  (let [ctx {:complete (fn [_ _] {:start 0 :candidates [{:value "rex" :group "commands"} {:value "rexctl"}
                                                         {:value "rex" :group "history"}]})
             :history (constantly [])}
        es (editor/handle (editor/fresh {:buf "re" :cur 2}) [:action :complete] ctx)]
    (is (= ["rex" "rexctl"] (mapv :value (get-in es [:comp :cands]))))
    (is (= "commands" (get-in es [:comp :cands 0 :group])))))

(deftest prefix-search-goes-both-ways
  (let [hist ["echo alpha-1" "echo beta-2" "echo alpha-3"]]
    (is (= [2 "echo alpha-3"] (e/search hist "echo a" "echo a" 3 :up)))
    (is (= [0 "echo alpha-1"] (e/search hist "echo a" "echo alpha-3" 2 :up)))
    (is (nil? (e/search hist "echo a" "echo alpha-1" 0 :up)))
    (is (= [2 "echo alpha-3"] (e/search hist "echo a" "echo alpha-1" 0 :down)))
    (is (nil? (e/search hist "zzz" "zzz" 3 :up)))))
