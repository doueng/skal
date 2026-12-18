(ns skal.native-handoff-test
  "kaj hands skal a live socket as KAJ_NATIVE_FD. A program skal runs alone
  in the foreground (tern, say) inherits it at fd 3 with KAJ_NATIVE_FD=3, so
  it can bind its own SGTG v2 surface; pipelines, captures and background
  jobs see neither the variable nor any fd beyond 0-2."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [babashka.fs :as fs]
            [skal.exec :as ex]
            [skal.parse :as p]
            [skal.posix :as px]
            [skal.state :as st]))

(defn- with-dir [f]
  (let [dir (str (fs/create-temp-dir {:prefix "skal-handoff-"}))
        cwd @st/cwd
        env @st/env]
    (reset! st/cwd dir)
    (try (f) (finally (reset! st/cwd cwd) (reset! st/env env) (fs/delete-tree dir)))))

(use-fixtures :each with-dir)

(defn- socket-pair
  "Two connected Unix stream sockets [ours theirs], as kaj's socketpair."
  []
  (let [path (str @st/cwd "/kaj.sock")
        l (snabb.impl/sock-listen-unix* path 1)
        theirs (snabb.impl/sock-connect-unix* path)
        ours (snabb.impl/sock-accept* l 2000)]
    (snabb.impl/sock-close* l)
    [ours theirs]))

;; What a child saw: its KAJ_NATIVE_FD, what fd 3 is, and its open fds.
;; No $(...): sh would open a pipe of its own, on fd 3. ls and readlink look
;; at sh's fds from outside, and the trailing true keeps sh from exec'ing ls.
(def ^:private probe
  "echo \"env=${KAJ_NATIVE_FD-unset}\"; printf fd3=; readlink /proc/$$/fd/3; echo; ls /proc/$$/fd; true")

(def ^:private report (str "sh -c '" probe "'"))

(defn- parse-report [s]
  (let [ls (str/split-lines s)
        kv (into {} (for [l ls :let [[k v] (str/split l #"=" 2)] :when v] [k v]))]
    {:env (get kv "env") :fd3 (get kv "fd3")
     :fds (set (keep #(when (re-matches #"\d+" %) (parse-long %)) ls))}))

(defn- run-interactive [line]
  (ex/run-line (p/parse line) {:mode :interactive :emit (fn [_]) :src line}))

(defn- out [] (slurp (str @st/cwd "/out.txt")))

(deftest foreground-program-inherits-the-native-socket
  (let [[ours theirs] (socket-pair)]
    (try
      (swap! st/env assoc "KAJ_NATIVE_FD" (str theirs))
      (snabb.impl/sock-write* ours (.getBytes "ping\n"))
      (is (= 0 (run-interactive
                (str "sh -c 'read -r x <&3; echo \"got=$x\"; echo hello-kaj >&3; " probe "' > out.txt"))))
      (let [r (parse-report (out))]
        (testing "the advertised fd number is where the socket is"
          (is (= "3" (:env r)))
          (is (str/starts-with? (:fd3 r) "socket:")))
        (testing "readable: the child read what kaj's end wrote"
          (is (str/includes? (out) "got=ping")))
        (testing "writable: kaj's end reads what the child wrote"
          (is (= "hello-kaj\n" (some-> (snabb.impl/sock-read* ours 64 2000) (String.)))))
        (testing "nothing else leaks: only stdio and the socket"
          (is (= #{0 1 2 3} (:fds r)))))
      (finally (snabb.impl/sock-close* ours) (snabb.impl/sock-close* theirs)))))

(deftest other-spawns-get-neither-the-variable-nor-the-fd
  (let [[ours theirs] (socket-pair)
        clean {:env "unset" :fd3 "" :fds #{0 1 2}}]
    (try
      (swap! st/env assoc "KAJ_NATIVE_FD" (str theirs))
      (testing "a capture"
        (is (= clean (parse-report (ex/capture report)))))
      (testing "each program of a pipeline"
        (is (= 0 (run-interactive (str report " | cat > out.txt"))))
        (is (= clean (parse-report (out))))
        (is (= 0 (run-interactive (str "echo x | " report " > out.txt"))))
        (is (= clean (parse-report (out)))))
      (testing "a background job"
        (fs/delete-if-exists (str @st/cwd "/out.txt"))
        (is (= 0 (binding [*err* (java.io.StringWriter.)] (run-interactive (str report " > out.txt &")))))
        (let [[_ j] (first @st/jobs)]
          (px/waitpid (:pgid j) 0)
          (reset! st/jobs (sorted-map)))
        (is (= clean (parse-report (out)))))
      (finally (snabb.impl/sock-close* ours) (snabb.impl/sock-close* theirs)))))

(deftest a-stale-kaj-native-fd-is-dropped
  (testing "a number that is no socket here (an ancestor's): no fd, no variable, and the program still runs"
    (let [[r w] (px/pipe)]
      (try
        (swap! st/env assoc "KAJ_NATIVE_FD" (str r))
        (is (= 0 (run-interactive (str report " > out.txt"))))
        (is (= {:env "unset" :fd3 "" :fds #{0 1 2}} (parse-report (out))))
        (finally (px/close r) (px/close w))))))
