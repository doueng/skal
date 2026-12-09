(ns skal.programs
  "The programs on PATH, by name, remembered between lookups (T383).
  Typing looks a command up on every key (highlighting) and Tab lists them
  all; both read one cache instead of the disk. The cache holds while PATH
  is the same and each of its folders has the same real path (a Guix
  profile switch moves bin to a new store folder) and mtime (a file added
  to or removed from ~/.local/bin). Typing checks that at most every
  *recheck-ms*; running a command looks it up afresh, so a
  program that just appeared runs at once. hash lists what is remembered,
  hash -r forgets it all."
  (:require [clojure.string :as str]
            [skal.state :as st])
  (:import [java.io File]))

(def ^:dynamic *recheck-ms*
  "How stale the cache may be while typing. Checking costs a realpath and a
  stat per PATH folder (about 50 us on 8), more than one uncached lookup."
  500)

;; {:path PATH :stamp [[real-dir mtime] | nil ...] :at nanoTime of the check
;;  :hits {name path-or-nil} :names sorted-set or nil}
(defonce ^:private cache (atom nil))

(defn- dirs [path] (remove str/blank? (str/split path #":")))

(defn- stamp [path]
  (mapv (fn [^String d] (let [f (File. d)]
                          (when (.isDirectory f) [(.getCanonicalPath f) (.lastModified f)])))
        (dirs path)))

(defn- program? [^File f] (and (.canExecute f) (not (.isDirectory f))))

(defn scan
  "The first program named n on path, read from the disk: what lookup must
  agree with."
  [path n]
  (some (fn [^String d] (let [f (File. d ^String n)] (when (program? f) (str f)))) (dirs path)))

(defn scan-names
  "The names of the programs on path, read from the disk."
  [path]
  (into (sorted-set)
        (mapcat (fn [^String d] (for [^File f (.listFiles (File. d)) :when (program? f)] (.getName f))))
        (dirs path)))

(defn- current
  "The cache for PATH now, checked against the disk if it is older than
  *recheck-ms* and emptied if a folder changed."
  []
  (let [path (get @st/env "PATH" "")
        now (System/nanoTime)
        c @cache]
    (if (and c (= path (:path c)) (< (- now (:at c)) (* 1000000 *recheck-ms*)))
      c
      (let [s (stamp path)]
        (swap! cache (fn [c] (if (and c (= path (:path c)) (= s (:stamp c)))
                               (assoc c :at now)
                               {:path path :stamp s :at now :hits {}})))))))

(defn- remember!
  "Adds k v to the cache c was read from, unless it has since been replaced."
  [c k v]
  (swap! cache (fn [x] (if (and (= (:path x) (:path c)) (= (:stamp x) (:stamp c))) (assoc-in x k v) x)))
  v)

(defn lookup
  "The path of the program named n on PATH, or nil. fresh, as running a
  command does, reads the disk even when n is remembered (about 20 us,
  against a fork of milliseconds): a chmod +x moves no folder's mtime, and
  the file it makes runnable may come before the one remembered."
  ([n] (lookup n false))
  ([n fresh]
   (let [c (current)]
     (if (and (not fresh) (contains? (:hits c) n))
       (get (:hits c) n)
       (remember! c [:hits n] (scan (:path c) n))))))

(defn names
  "The names of the programs on PATH, for completion."
  []
  (let [c (current)]
    (or (:names c) (remember! c [:names] (scan-names (:path c))))))

(defn hash-table
  "hash: the programs the shell has looked up, as {:name :path}, :path nil
  for a name that is not on PATH. hash -r forgets them and the names Tab
  offers, as bash's hash -r and zsh's rehash do."
  [& args]
  (if (some #{"-r"} args)
    (do (reset! cache nil) [])
    (for [[n p] (sort (:hits (current)))] {:name n :path p})))
