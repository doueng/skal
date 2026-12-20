(ns skal.lscolors-property-test
  "skal's ls, drawn with colour, against GNU ls: a random directory of
  files, executables, directories and links to files and directories,
  named from a small pool of suffixes that overlap (.gz, .tar.gz) or
  differ only in case, under a random LS_COLORS in skal's environment
  (unset, GNU's default, or random kinds and suffixes). Each name's cell
  is drawn in the code `ls --color=always` prints that name in, both as a
  whole table (render) and streamed row by row (row-format), and taking
  the colour out leaves the table drawn without colour, column for column."
  (:require [clojure.test :refer [deftest]]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [babashka.fs :as fs]
            [babashka.process :as process]
            [skal.builtins :as b]
            [skal.lscolors :as lscolors]
            [skal.pbt :as pbt]
            [skal.state :as st]
            [skal.table :as table]))

(def kinds [:file :exec :dir :link-file :link-dir])

(def families [[".gz" ".tar.gz" ".tar" ""] [".png" ".Png" ".PNG" ""] ["~" ".c" ".md" ""]])

(defn- gen-name [pool]
  (gen/let [stem (gen/elements ["a" "b c" "x.y" "café"]) sfx (gen/elements pool) upper? gen/boolean]
    (let [n (str stem sfx)] (if upper? (str/upper-case n) n))))

(def gen-code (gen/elements ["01;34" "01;36" "00;90" "01;31" "38;5;208" "0" "1" "35"]))

(defn- gen-ls-colors [pool]
  (gen/one-of [(gen/return nil)
               (gen/return lscolors/gnu-default)
               (gen/let [ks (gen/vector (gen/tuple (gen/elements ["di" "ln" "ex" "fi"]) gen-code) 0 4)
                         ss (gen/vector (gen/tuple (gen/elements (remove empty? pool)) gen-code) 0 5)]
                 (str/join ":" (concat (for [[k c] ks] (str k "=" c)) (for [[s c] ss] (str "*" s "=" c)))))]))

(defn- make! [dir name kind]
  (let [p (str dir "/" name)
        sh (fn [& args] @(process/process (vec args) {:out :string :err :string}))]
    (case kind
      :file (spit p "")
      :exec (do (spit p "") (sh "chmod" "755" p))
      :dir (fs/create-dirs p)
      :link-file (do (spit (str dir "/.target") "") (sh "ln" "-s" ".target" p))
      :link-dir (do (fs/create-dirs (str dir "/.tdir")) (sh "ln" "-s" ".tdir" p)))))

(defn- gnu-codes [dir ls-colors]
  (let [env (assoc (into {} (System/getenv)) "LS_COLORS" (if (str/blank? ls-colors) lscolors/gnu-default ls-colors))
        {:keys [out]} @(process/process ["ls" "--color=always" "-1" "-U" "--quoting-style=literal"]
                                        {:dir dir :env env :out :string :err :string})]
    (into {} (for [line (str/split-lines out)
                   :let [line (str/replace line #"^(\u001b\[0?m)+" "")
                         [_ code name] (re-matches #"\u001b\[([0-9;]*)m(.*)\u001b\[0?m" line)]]
               (if name
                 [name (when-not (re-matches #"0*" code) code)]
                 [(str/replace line #"\u001b\[0?m$" "") nil])))))

(def ^:private sgr #"\u001b\[[0-9;]*m")

(defn- name-codes
  "name -> the code its cell is drawn in, from lines of a coloured table
  whose rows are rows (in order, after the header and rule)."
  [lines rows]
  (into {} (map (fn [line r]
                  (let [nm (:name r)
                        m (re-find (re-pattern (str "\u001b\\[([0-9;]*)m" (java.util.regex.Pattern/quote nm) "\u001b\\[0m")) line)]
                    [nm (second m)]))
                (drop 2 lines) rows)))

(def prop-like-gnu-ls
  (prop/for-all [[ls-colors entries] (gen/bind (gen/elements families)
                                               (fn [pool] (gen/tuple (gen-ls-colors pool)
                                                                     (gen/vector (gen/tuple (gen-name pool) (gen/elements kinds)) 1 8))))]
    (let [dir (str (fs/create-temp-dir {:prefix "skal-lscolors"}))
          entries (into {} entries)
          env @st/env]
      (try
        (doseq [[n k] entries] (make! dir n k))
        (swap! st/env #(if ls-colors (assoc % "LS_COLORS" ls-colors) (dissoc % "LS_COLORS")))
        (let [rows (vec (b/ls dir))
              gnu (gnu-codes dir ls-colors)
              whole (str/split-lines (table/render rows {:width 200 :color true}))
              {:keys [header row]} (table/row-format rows {:width 200 :color true :index true})
              streamed (into header (map-indexed row rows))
              plain (str/split-lines (table/render rows {:width 200 :color false}))
              want (select-keys gnu (map :name rows))]
          (pbt/record-all! (map second entries))
          (pbt/reached! (some some? (vals want)) :coloured)
          (pbt/reached! (some nil? (vals want)) :plain)
          (pbt/reached! (some #(re-find #"[A-Z]" %) (keys want)) :upper)
          (and (= want (name-codes whole rows))
               (= want (name-codes streamed rows))
               (= plain (mapv #(str/replace % sgr "") whole))))
        (finally
          (reset! st/env env)
          (fs/delete-tree dir))))))

(deftest ls-names-drawn-as-gnu-ls-draws-them
  (pbt/check! prop-like-gnu-ls {:trials 60 :ns "skal.lscolors-property-test"
                                :reach (into kinds [:coloured :plain :upper])}))
