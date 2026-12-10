(ns skal.keymap
  "The keymap: src/skal/keymap.edn, with ~/.config/skal/keymap.edn merged
  over it. A binding maps a key (skal.keys) to a skal action, a keyword,
  or to a widget name, a string (skal.editor's named-widgets)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [skal.keys :as keys]
            [skal.state :as st]))

(def glue-actions
  "Actions skal.repl does itself, outside skal.edit: they need the terminal."
  {:clear-screen "clear the screen and redraw the prompt"
   :edit-in-editor "edit the line in $VISUAL or $EDITOR"
   :nothing "do nothing (Alt+Space is the Rex prefix)"
   :prevd-if-empty "at an empty prompt, back to the folder before (prevd)"
   :nextd-if-empty "at an empty prompt, forward a folder (nextd); else complete"
   :complete "complete the word: what the candidates share, then the pager (as fish)"
   :complete-backward "in the completion pager, the one before; else complete"})

(defn user-file []
  (str (st/xdg-dir "XDG_CONFIG_HOME" ".config" false) "/keymap.edn"))

(defn defaults []
  (edn/read-string
   (or (some-> (io/resource "skal/keymap.edn") slurp)
       (when-let [v (and (find-ns 'skal.native) (resolve 'skal.native/keymap-edn))]
         (@v)))))

(defn merge-keymaps
  "m2 over m1: the tables by key, a nil value removing the key."
  [m1 m2]
  (reduce-kv (fn [acc k v]
               (if (map? v)
                 (assoc acc k (reduce-kv (fn [t key a] (if (nil? a) (dissoc t key) (assoc t key a)))
                                         (get acc k {}) v))
                 (assoc acc k v)))
             m1 m2))

(defn check
  "The bindings of keymap km in table tbl, as [canonical-key action], with a
  problem string for each binding that cannot be used. known? says whether a
  keyword action exists."
  [km tbl known?]
  (reduce-kv (fn [acc k a]
               (let [ck (try (keys/canonical k) (catch Exception e (ex-message e)))]
                 (cond
                   (not (try (keys/sequences k) (catch Exception _ nil))) (update acc :problems conj (str "keymap: " ck))
                   (and (keyword? a) (not (known? a))) (update acc :problems conj (str "keymap: " k ": unknown action " a))
                   (not (or (keyword? a) (string? a))) (update acc :problems conj (str "keymap: " k ": " (pr-str a) " is not an action"))
                   :else (update acc :bindings conj [ck a]))))
             {:bindings [] :problems []}
             (get km tbl)))

(defn load-keymap
  "The defaults with the user's keymap file over them, and any problems reading it."
  []
  (let [f (io/file (user-file))]
    (if (.exists f)
      (try {:keymap (merge-keymaps (defaults) (edn/read-string (slurp f)))}
           (catch Exception e {:keymap (defaults) :problems [(str (user-file) ": " (ex-message e))]}))
      {:keymap (defaults)})))

(defn prepare
  "The keymap ready to bind: {:editing-mode, :insert and :normal as [[key
  action sequences] ...], :problems}. Pure work, so skal.main runs it on a
  thread of its own while the prompt loads."
  []
  (let [{:keys [keymap problems]} (load-keymap)
        any (constantly true)
        tables (into {} (for [tbl [:insert :normal]] [tbl (check keymap tbl any)]))
        bound (into {} (for [tbl [:insert :normal]]
                         [tbl (vec (for [[k a] (:bindings (tables tbl))] [k a (keys/sequences k)]))]))]
    (assoc bound
           :editing-mode (:editing-mode keymap)
           :problems (into (vec problems) (mapcat :problems (vals tables))))))
