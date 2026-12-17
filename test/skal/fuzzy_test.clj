(ns skal.fuzzy-test
  "Ctrl+R's matching (skal.fuzzy) is fzf's: the same lines in the same
  order as `fzf --filter --scheme=history --algo=v1` for queries made from
  the lines themselves, and the query syntax and smart case it documents."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.fuzzy :as f]
            [skal.pbt :as pbt]))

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

;; ------------------------------------------------------------ dynamic corpus & invariants

(def ^:private gen-dyn-line
  (gen/fmap #(str/join " " %)
            (gen/vector (gen/elements ["git" "status" "café" "λ" "日本語" "fooBar" "src/a_b.clj"
                                       "hello world" "--flag=42" "make" "test" "pop"])
                        1 4)))

(def ^:private gen-dyn-corpus
  (gen/vector gen-dyn-line 1 15))

(defn- gen-term-from [lines]
  (gen/one-of
   [(gen/let [line (gen/elements lines)
              start (gen/choose 0 (dec (count line)))
              len (gen/choose 1 5)
              keep (gen/vector gen/boolean 5)
              upper? (gen/frequency [[5 (gen/return false)] [1 (gen/return true)]])
              mark (gen/frequency [[6 (gen/return "")] [1 (gen/return "'")] [1 (gen/return "^")]
                                   [1 (gen/return "!")] [1 (gen/return "!^")] [1 (gen/return "!'")]])
              dollar? (gen/frequency [[6 (gen/return false)] [1 (gen/return true)]])]
      (let [s (subs line start (min (count line) (+ start len)))
            s (apply str (keep-indexed (fn [i c] (when (or (zero? i) (nth keep i true)) c)) s))
            s (str/replace s #"[\s\\]" "")]
        (str mark (if upper? (str/upper-case s) s) (when dollar? "$"))))
    (gen/elements ["git\\ status" "café" "λ" "zzzz_never_matches_999"])]))

(defn- gen-query-from [lines]
  (gen/let [ts (gen/vector (gen-term-from lines) 1 3)
            seps (gen/vector (gen/frequency [[4 (gen/return " ")] [1 (gen/return " | ")]]) 2)]
    (apply str (first ts) (mapcat vector seps (rest ts)))))

(deftest search-positions-and-ranking-invariants
  (pbt/check!
   (prop/for-all [[lines q] (gen/let [lines gen-dyn-corpus
                                      q (gen-query-from lines)]
                              [lines q])]
     (let [cands (f/candidates lines)
           hits (f/search cands q)
           rank-of (into {} (map-indexed (fn [i c] [(:line c) i]) cands))]
       (pbt/reached! (seq hits) :non-empty-hits)
       (pbt/reached! (empty? hits) :no-hits)
       (pbt/reached! (str/includes? q "\\ ") :escaped-space)
       (pbt/reached! (str/includes? q " | ") :or-query)
       (and
        ;; Every hit's :pos is strictly increasing and within [0, count(line))
        (every? (fn [{:keys [line pos score]}]
                  (and (integer? score)
                       (vector? pos)
                       (every? #(and (integer? %) (<= 0 % (dec (count line)))) pos)
                       (or (< (count pos) 2) (apply < pos))))
                hits)
        ;; Scores are non-increasing, and equal scores break ties by recency (smaller rank index first)
        (every? (fn [[a b]]
                  (or (> (:score a) (:score b))
                      (and (= (:score a) (:score b))
                           (< (rank-of (:line a)) (rank-of (:line b))))))
                (partition 2 1 hits)))))
   {:trials 120 :max-size 25 :ns 'skal.fuzzy-test
    :reach #{:non-empty-hits :no-hits :escaped-space :or-query}}))

;; ------------------------------------------------------------ against fzf

(def ^:private fzf (some-> (fs/which "fzf") str))

(defn- theirs [lines q]
  (let [in (str/join "\u0000" (map :line (f/candidates lines)))
        {:keys [out exit]} (p/sh [fzf "--filter" q "--scheme=history" "--algo=v1" "--literal" "--read0" "--print0"] {:in in})]
    (when (#{0 1} exit) (vec (remove str/blank? (str/split out #"\u0000"))))))

(deftest same-as-fzf
  (if-not fzf
    (println "SKIPPED same-as-fzf: no fzf on PATH")
    (pbt/check!
     (prop/for-all [q (gen-query-from corpus)]
       (let [mine (ours q)
             fzf-res (theirs corpus q)]
         (pbt/reached! (seq mine) :matched)
         (pbt/reached! (empty? mine) :unmatched)
         (= fzf-res mine)))
     {:trials 60 :ns 'skal.fuzzy-test :reach #{:matched :unmatched}})))
