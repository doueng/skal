(ns skal.complete-test
  (:require [babashka.fs :as fs]
            [clojure.test :refer [deftest is]]
            [skal.complete :as c]
            [skal.exec :as ex]
            [skal.programs :as programs]
            [skal.state :as st]))

(defn- vals-at [line word] (map :value (c/candidates line (count line) word)))

(deftest keys-of-the-value-flowing-in
  (is (= [":size"] (vals-at "ls | (filter #(> (:s" ":s")))
  (is (some #{":mem"} (vals-at "ps | (sort-by :mem) | (take 5) | (map :" ":")) "filter, sort and take keep the keys")
  (is (= [":used" ":use%"] (vals-at "(->> (df) (filter #(> (:u" ":u")))
  (is (= [":mount"] (vals-at "^df -k | parse df | (map :m" ":m")))
  (is (= [":description"] (vals-at "jj-log -r @ | (map :d" ":d")) "a | inside an argument is not a stage")
  (is (empty? (filter #(= ":size" %) (vals-at "ls | (map :name) | (filter :s" ":s"))) "map changes the shape"))

(deftest arguments-that-know-their-values
  (is (= ["jj-diff"] (vals-at "parse j" "j")))
  (is (= ["post" "put" "patch"] (vals-at "http p" "p")))
  (is (= ["edn"] (vals-at "to e" "e")))
  (is (every? #(.endsWith ^String % "/") (vals-at "cd " "")) "cd offers folders only"))

(deftest programs-added-to-path-later
  ;; A name looked up while missing, then added to a PATH directory, as when
  ;; stow links a new script into ~/.local/bin, runs and completes (T376).
  ;; Typing may see the cache up to *recheck-ms* stale; 0 checks every time.
  (binding [programs/*recheck-ms* 0]
   (let [dir (str (fs/create-temp-dir {:prefix "skal-path-"}))
         f (str dir "/skal-later-prog")
         old @st/env]
    (try
      (swap! st/env assoc "PATH" (str dir ":" (get old "PATH" "")))
      (is (nil? (ex/which "skal-later-prog")))
      (is (not (contains? (programs/names) "skal-later-prog")))
      (spit f "#!/bin/sh\n")
      (fs/set-posix-file-permissions f "rwxr-xr-x")
      ;; A directory's mtime has a resolution of a second or finer; make the
      ;; change visible however coarse it is.
      (fs/set-last-modified-time dir (java.nio.file.attribute.FileTime/fromMillis (+ 2000 (System/currentTimeMillis))))
      (is (= f (ex/which "skal-later-prog")))
      (is (contains? (programs/names) "skal-later-prog"))
      (fs/delete f)
      (fs/set-last-modified-time dir (java.nio.file.attribute.FileTime/fromMillis (+ 4000 (System/currentTimeMillis))))
      (is (nil? (ex/which "skal-later-prog")) "nor stays after it is removed")
      (is (not (contains? (programs/names) "skal-later-prog")))
      (finally (reset! st/env old) (fs/delete-tree dir))))))
