(ns skal.fuzzy-test
  "Ctrl+R's matching (skal.fuzzy) is fzf's: the same lines in the same
  order as `fzf --filter --scheme=history --algo=v1` for queries made from
  the lines themselves, and the query syntax and smart case it documents."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.fuzzy :as f]))

(def corpus
  "History, oldest first: paths, flags, camelCase, digits, punctuation,
  capitals, a repeat and a line of two lines."
  ["git status" "git stash pop" "guix system reconfigure ~/guix/config.scm"
   "ls src/skal | where :size gt 10kb" "cd ~/projects/skal" "cd projects"
   "jj log -r 'ancestors(@,4)'" "jj git push --remote origin --bookmark main"
   "(->> (ps) (map :name) frequencies)" "ps | top 5 :mem" "git status"
   "snabb -cp src:test -m skal.test-runner" "curl -sL https://example.com/a_b/c-d.json"
   "(defn fooBar [x] (inc x))" "echo HELLO World" "make check2 QUICK=1"
   "rg -l TODO src/" "rm -rf /tmp/build_42" "vi README.md" "(def x\n  42)"
   "gst" "git log --oneline --graph" "docker run -it ubuntu:24.04 bash"
   "ssh user@host.example.org -p 2222" "tar xzf node-v20.1.0-linux-x64.tar.gz"
   "café crème brûlée" "busybox httpd -f -p 8000" "cd .." "git status"])

(defn- ours [q] (mapv :line (f/search (f/candidates corpus) q)))

(deftest newest-first-each-once
  (is (= ["git status" "cd .." "busybox httpd -f -p 8000"] (take 3 (ours ""))))
  (is (= 1 (count (filter #{"git status"} (ours ""))))
      "git status ran three times and shows once")
  (is (= (count (distinct corpus)) (count (ours "")))))

(deftest fuzzy-letters-in-order
  (is (= ["gst" "git status" "git stash pop"] (take 3 (ours "gst")))
      "gst in a row first, then g and st starting words, the newer first")
  (is (some #{"guix system reconfigure ~/guix/config.scm"} (ours "gsr")))
  (is (not-any? #{"git status"} (ours "tsg")) "letters out of order miss")
  (is (= {:score 75 :pos [0 4 5]} (f/match (f/parse "gst") "git status"))
      "fzf's sum: g 16+2x8, gaps -3 -1 -1, s 16+8, t 16+8 for the run"))

(deftest terms-and-operators
  (testing "words apart by spaces must all match"
    (is (= ["git stash pop"] (ours "git pop"))))
  (testing "'exact, ^prefix, suffix$, !absent"
    (is (= ["cd projects" "cd ~/projects/skal"] (ours "'projects")) "equal scores, newer first")
    (is (= ["cd .." "cd projects" "cd ~/projects/skal"] (ours "^cd")))
    (is (= ["rg -l TODO src/"] (ours "src/$")))
    (is (= ["git stash pop"] (ours "^git !status !log"))))
  (testing "^equal$, and | between words takes either"
    (is (= ["gst"] (ours "^gst$")))
    (is (= #{"vi README.md" "rg -l TODO src/"} (set (ours "readme | 'todo"))))))

(deftest smart-case
  (is (some #{"echo HELLO World"} (ours "hello")) "lower case matches any case")
  (is (= ["echo HELLO World"] (ours "HELLO")))
  (is (empty? (ours "Hello")) "a capital makes the term match case"))

(deftest multi-line-lines
  (let [{:keys [pos]} (f/match (f/parse "x42") "(def x\n  42)")]
    (is (= [5 9 10] pos) "indices count the newline")))

;; ------------------------------------------------------------ against fzf

(def ^:private fzf (some-> (fs/which "fzf") str))

(defn- theirs [q]
  (let [in (str/join "\u0000" (map :line (f/candidates corpus)))
        {:keys [out exit]} (p/sh [fzf "--filter" q "--scheme=history" "--algo=v1" "--literal" "--read0" "--print0"] {:in in})]
    (when (#{0 1} exit) (vec (remove str/blank? (str/split out #"\u0000"))))))

(def ^:private gen-term
  "A query word: a run of letters of a corpus line, some dropped, some
  capitalised, now and then marked ' ^ ! !^ !' or $."
  (gen/let [line (gen/elements corpus)
            start (gen/choose 0 (dec (count line)))
            len (gen/choose 1 6)
            keep (gen/vector gen/boolean 6)
            upper? (gen/frequency [[5 (gen/return false)] [1 (gen/return true)]])
            mark (gen/frequency [[6 (gen/return "")] [1 (gen/return "'")] [1 (gen/return "^")] [1 (gen/return "!")] [1 (gen/return "!^")] [1 (gen/return "!'")]])
            dollar? (gen/frequency [[6 (gen/return false)] [1 (gen/return true)]])]
    (let [s (subs line start (min (count line) (+ start len)))
          s (apply str (keep-indexed (fn [i c] (when (or (zero? i) (nth keep i true)) c)) s))
          s (str/replace s #"[\s\\]" "")]
      (str mark (if upper? (str/upper-case s) s) (when dollar? "$")))))

(def ^:private gen-query
  "Terms apart by spaces, or now and then by | to take either."
  (gen/let [ts (gen/vector gen-term 1 4)
            seps (gen/vector (gen/frequency [[4 (gen/return " ")] [1 (gen/return " | ")]]) 3)]
    (apply str (first ts) (mapcat vector seps (rest ts)))))

(deftest same-as-fzf
  (if-not fzf
    (println "SKIPPED same-as-fzf: no fzf on PATH")
    (doseq [seed [1 2 3]]
      (let [r (tc/quick-check 60 (prop/for-all [q gen-query] (= (theirs q) (ours q))) :seed seed)]
        (is (:pass? r) (pr-str (select-keys r [:seed :shrunk])))))))
