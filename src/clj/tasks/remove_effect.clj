(ns tasks.remove-effect
  (:require
   [clojure.java.io :as io]
   [rewrite-clj.node :as n]
   [rewrite-clj.zip :as z]
   [clojure.string :as str]))

(def cutlery
  (-> "
(defn command-rezall
  [state side]
  (resolve-ability
    state side
    {:optional
     {:prompt \"Rez all cards and turn cards in archives faceup?\"
      :waiting-prompt true
      :yes-ability {:async true
                    :effect (effect (swap! state update-in [:corp :discard] #(map (fn [c] (assoc c :seen true)) %))
                                 (wait-for
                                   (rez-all state side (remove rezzed? (all-installed state side)))
                                   (continue-ability
                                     state side
                                     (rez-all-turn-agendas-faceup (all-installed state side))
                                     card nil)))}}}
    (make-card {:title \"/rez-all command\"}) nil))
"
      (z/of-string)
      (z/up)))

(defn add-state-side
  [zloc]
  (if (z/list? zloc)
    (let [zloc (z/down zloc)]
      (if-let [zloc (z/right zloc)]
        (if (and (n/keyword-node? (z/node zloc))
                 (#{:corp :runner} (z/sexpr zloc)))
          (-> zloc
              (z/insert-left 'state)
              (z/up))
          (-> zloc
              (z/insert-left 'state)
              (z/insert-left 'side)
              (z/up)))
        (-> zloc
            (z/insert-right 'side)
            (z/insert-right 'state)
            (z/up))))
    zloc))

(defn edit-body-form [zloc]
  (let [zloc (if (z/whitespace-or-comment? zloc)
               zloc
               (add-state-side zloc))]
    (if-let [zloc (z/right* zloc)]
      (recur zloc)
      (z/up zloc))))

(defn replace-effect
  [zloc]
  (-> zloc
      (z/down)
      (z/replace 'req)
      (z/up)))

(defn update-call
  [zloc]
  (-> zloc
      (replace-effect)
      (z/down)
      (edit-body-form)))

(comment
  (-> cutlery
      (z/prewalk effect-zloc? update-call)
      (z/string)))

(defn effect-zloc? [zloc]
  (and (z/list? zloc)
       (= "effect"
          (-> zloc z/down z/string))))

(defn update-req-fn [zloc]
  (if-let [req (z/get zloc :req)]
    (when (and (z/list? req)
               (= 'req (first (z/sexpr req))))
      (let [req-v (-> req
                     (z/down)
                     (z/right))]
        (when (and (z/list? req-v)
                   (= 'and (first (z/sexpr req-v))))
          (-> req-v
              (z/down)
              (z/remove)
              (z/splice)))))
    zloc))

(defn wait-for-node? [zloc]
  (and (z/list? zloc)
    (some-> (first (n/children (z/node zloc))) n/symbol-node?)
    (-> zloc z/down z/sexpr name (= "wait-for"))))

(defn update-wait-for [zloc]
  (let [p' (fn [zloc]
             (when zloc
               (let [node (z/node zloc)]
                 (or (and (n/symbol-node? node)
                       (str/includes? (n/string node) "eid"))
                   (and (= :list (n/tag node))
                     (str/includes? (n/string (first (n/children node))) "make-eid"))))))
        p? (fn [zloc]
             (cond
               (z/vector? zloc) (z/find (z/down (z/next (z/down zloc))) p')
               (z/list? zloc) (p' (z/down zloc))))
        zloc (-> zloc z/down z/right)]
    (when-not (z/find-depth-first (z/subzip zloc) p?)
      (let [zloc (if (z/vector? zloc)
                   (z/down (z/right (z/down zloc)))
                   (z/down zloc))]
        (-> zloc
          (z/right)
          (z/right)
          (z/insert-right (n/coerce '(make-eid state eid))))))))

(defn rewrite-file [zloc]
  (z/prewalk zloc wait-for-node? update-wait-for))

(comment
  (-> cutlery
      (rewrite-file)
      (z/sexpr)))

(defn process-file [file]
  (->> (z/of-file file)
       (z/up)
       (rewrite-file)
       (z/root-string)
       (spit file)))

(comment
  (doseq [file (sort (file-seq (io/file "src/clj/game")))
          :when (.isFile file)
          :when (not (str/includes? (str file) "macros"))]
    (prn (str file))
    (process-file file))
  )
