#!/usr/bin/env snabb
;; Reads the screen bytes of test/session/resize.json: the table printed
;; before the window shrank fills 120 columns, the one after fits in 60.
(require '[clojure.string :as str])

(let [text (String. (.readAllBytes System/in) "UTF-8")
      text (str/replace text #"\x1b\[[0-9;?]*[ -/]*[@-~]|\x1b[=>]|\x1b\][^\x07\x1b]*(\x07|\x1b\\)" "")
      i (str/index-of text "RESIZED")
      [before after] (if i [(subs text 0 i) (subs text (+ i 7))] [text ""])
      widest (fn [part]
               (->> (str/split (str/replace part "\r" "") #"\n" -1)
                    (filter #(and (str/includes? % "aaaa") (str/includes? % "bbbb")))
                    (map #(count (str/trimr %)))
                    (reduce max 0)))
      b (widest before) a (widest after)]
  (if (and (< 60 b 121) (< 0 a 61))
    (println (format "resize ok (%d then %d columns)" b a))
    (do (binding [*out* *err*]
          (println (format "resize: table widths %d before and %d after, wanted over 60 then at most 60" b a)))
        (System/exit 1))))
