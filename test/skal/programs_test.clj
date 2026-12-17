(ns skal.programs-test
  "skal.programs: a command looked up through the cache is the one a fresh
  scan of PATH finds, after PATH and the folders on it change (T383)."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.exec :as ex]
            [skal.pbt :as pbt]
            [skal.programs :as programs]
            [skal.state :as st])
  (:import [java.nio.file.attribute FileTime]))

(defn- with-path
  "Calls f with PATH set to path, in a folder that exists (other tests
  leave the shell in one they deleted)."
  [path f]
  (let [old @st/env old-cwd @st/cwd]
    (try (swap! st/env assoc "PATH" path) (reset! st/cwd (System/getProperty "java.io.tmpdir")) (f)
         (finally (reset! st/env old) (reset! st/cwd old-cwd)))))

(defn- touch-dir!
  "Moves dir's mtime forward deterministically via monotonic clock atom `clock`."
  [clock dir]
  (let [t (swap! clock + 2000)]
    (fs/set-last-modified-time dir (FileTime/fromMillis t))))

(defn- prog! [f mode]
  (spit f "#!/bin/sh\necho ran\n")
  (fs/set-posix-file-permissions f (if (= mode :x) "rwxr-xr-x" "rw-r--r--")))

(defn- guix-profile!
  "A Guix-like profile: link points at the bin of a store folder whose mtime
  is 1 s after the epoch, as in /gnu/store."
  [link store]
  (fs/delete-if-exists link)
  (fs/create-sym-link link store)
  (fs/set-last-modified-time store (FileTime/fromMillis 1000)))

(deftest a-profile-switch-shows-new-programs
  (let [root (fs/create-temp-dir {:prefix "skal-prog-"})
        s1 (fs/create-dirs (fs/path root "store1"))
        s2 (fs/create-dirs (fs/path root "store2"))
        link (str (fs/path root "profile"))]
    (try
      (prog! (str (fs/path s2 "skal-new-tool")) :x)
      (guix-profile! link s1)
      (with-path link
        #(binding [programs/*recheck-ms* 0]
           (is (nil? (ex/which "skal-new-tool")))
           (guix-profile! link s2)
           (is (= (str link "/skal-new-tool") (ex/which "skal-new-tool")) "switching the profile counts")
           (is (contains? (programs/names) "skal-new-tool") "and Tab offers it")))
      (finally (fs/delete-tree root)))))

(deftest a-run-sees-a-program-made-executable
  ;; chmod +x changes no folder's mtime, so typing may still miss it, but
  ;; running the line finds it.
  (let [dir (fs/create-temp-dir {:prefix "skal-prog-"})
        f (str (fs/path dir "skal-chmod-tool"))]
    (try
      (prog! f :plain)
      (with-path (str dir)
        #(do (is (nil? (ex/which "skal-chmod-tool")))
             (fs/set-posix-file-permissions f "rwxr-xr-x")
             (is (= "ran" (str/trim (ex/capture "skal-chmod-tool"))))))
      (finally (fs/delete-tree dir)))))

(deftest hash-lists-and-forgets
  (let [dir (fs/create-temp-dir {:prefix "skal-prog-"})
        f (str (fs/path dir "skal-hashed"))]
    (try
      (prog! f :x)
      (with-path (str dir)
        #(do (programs/hash-table "-r")
             (ex/which "skal-hashed")
             (ex/which "skal-missing")
             (is (= [{:name "skal-hashed" :path f} {:name "skal-missing" :path nil}] (programs/hash-table)))
             (is (= [] (programs/hash-table "-r")))
             (is (= [] (programs/hash-table)) "hash -r forgets")))
      (finally (fs/delete-tree dir)))))

;; ------------------------------------------------------------ the cache equals a scan

(def ^:private names ["a" "b" "c"])
(def ^:private mutable ["d0" "d1" "d2"])

(defn- gen-op
  "Parameterized op generator (no such-that!): chmod-x only included when allow-chmod? is true."
  [allow-chmod?]
  (gen/one-of
   (cond-> [(gen/tuple (gen/return :add) (gen/elements mutable) (gen/elements names) (gen/elements [:x :plain]))
            (gen/tuple (gen/return :rm) (gen/elements mutable) (gen/elements names))
            (gen/tuple (gen/return :mkdir) (gen/elements ["late0" "late1"]))
            (gen/tuple (gen/return :switch) (gen/elements ["s0" "s1"]))
            (gen/tuple (gen/return :path) (gen/vector (gen/elements (into mutable ["profile" "late0" "late1" "missing" ""])) 0 6))
            (gen/tuple (gen/return :hash-r))
            (gen/tuple (gen/return :run) (gen/elements names))]
     allow-chmod?
     (conj (gen/tuple (gen/return :chmod-x) (gen/elements mutable) (gen/elements names) (gen/elements [:x :plain]))))))

(def ^:private gen-store
  (gen/vector (gen/tuple (gen/elements ["s0" "s1"]) (gen/elements names)) 0 4))

(defn- apply-op!
  "Does op to the tree at root and PATH. Adding or removing a file moves the
  folder's mtime deterministically; chmod-x does not."
  [clock root [k a b c]]
  (let [p #(str (fs/path root %))]
    (pbt/reached! k)
    (case k
      :add (do (prog! (p (str a "/" b)) c) (touch-dir! clock (p a)))
      :rm (when (fs/exists? (p (str a "/" b))) (fs/delete (p (str a "/" b))) (touch-dir! clock (p a)))
      :mkdir (when-not (fs/exists? (p a))
               (fs/create-dirs (p a))
               (prog! (p (str a "/a")) :x)
               (touch-dir! clock (p a)))
      :chmod-x (let [f (p (str a "/" b))]
                 (when (fs/exists? f)
                   (fs/set-posix-file-permissions f (if (= c :x) "rwxr-xr-x" "rw-r--r--"))))
      :switch (guix-profile! (p "profile") (p a))
      :path (swap! st/env assoc "PATH" (str/join ":" (map #(if (= "" %) "" (p %)) a)))
      :hash-r (programs/hash-table "-r")
      :run (ex/resolve-command a false true))))

(defn- agrees?
  "Whether each name's lookup equals a fresh scan, as typing sees it
  (typing? true, and Tab's list too) or as running does."
  [typing?]
  (let [path (get @st/env "PATH")]
    (and (every? #(= (programs/scan path %) (:path (ex/resolve-command % false (not typing?)))) names)
         (or (not typing?) (= (programs/scan-names path) (programs/names))))))

(defn- run-ops
  "Builds the tree, then after each op checks agreement: as typing does
  (rechecking every time) when typing? is true, else as running a line does."
  [store ops typing?]
  (let [root (fs/create-temp-dir {:prefix "skal-prop-"})
        clock (atom 1700000000000)
        old @st/env]
    (try
      (doseq [d (concat mutable ["s0" "s1"])] (fs/create-dirs (fs/path root d)))
      (doseq [[s n] store] (prog! (str (fs/path root s n)) :x))
      (guix-profile! (str (fs/path root "profile")) (str (fs/path root "s0")))
      (fs/set-last-modified-time (fs/path root "s1") (FileTime/fromMillis 1000))
      (swap! st/env assoc "PATH" (str/join ":" (map #(str (fs/path root %)) (conj mutable "profile" "late0"))))
      (programs/hash-table "-r")
      (every? (fn [op]
                (apply-op! clock root op)
                (if typing?
                  (binding [programs/*recheck-ms* 0] (agrees? true))
                  (agrees? false)))
              ops)
      (finally (reset! st/env old) (programs/hash-table "-r") (fs/delete-tree root)))))

(deftest lookup-equals-a-fresh-scan-while-typing
  (pbt/check!
   (prop/for-all [store gen-store
                  ops (gen/vector (gen-op false) 1 12)]
     (run-ops store ops true))
   {:trials 50 :ns 'skal.programs-test
    :reach #{:add :rm :mkdir :switch :path :hash-r :run}}))

(deftest lookup-equals-a-fresh-scan-when-running
  (pbt/check!
   (prop/for-all [store gen-store
                  ops (gen/vector (gen-op true) 1 16)]
     (run-ops store ops false))
   {:trials 50 :ns 'skal.programs-test
    :reach #{:add :rm :mkdir :chmod-x :switch :path :hash-r :run}}))
