;; Reproducer for art/corevector-fs#22 — plan-diff op-ordering.
;; Both reproducers from the issue, verbatim intent sequences.
;; Run: clojure -M -e "(load-file \"repro/issue_22_op_ordering.clj\")"
;;   or clojure -M:repro-22   (alias added alongside)
;; Exit 1 = at least one scenario does NOT converge (#22 reproduces)
;; Exit 0 = both converge (#22 absent / fixed)
(require '[corevector.fs.differ :as differ]
         '[corevector.fs.editor :as editor]
         '[corevector.fs.plan :as plan])

(defn- dir-e [] {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino 1 :dev 1})
(defn- file-e [] {:type :file :size 5 :mtime-ms 0 :mode 0644 :nlink 1 :ino 1 :dev 1})

(defn- converges? [old desired]
  (let [plan   (differ/plan-diff old desired)
        result (plan/simulate old (plan/canonical-order plan))]
    {:plan plan
     :ok   (= (select-keys result (keys desired)) desired)
     :got  (select-keys result (keys desired))}))

;; Reproducer 1 — removals-first reorder vs an mv whose :from a later write re-touches
(def old1 (sorted-map "a" (dir-e)))
(def desired1 (-> old1
                  (editor/move "a" "c")
                  (editor/write-content "a" "content1")
                  (editor/write-content "a" "content2")))

;; Reproducer 2 — implied-mkdirs vs a move that re-establishes a dir the plan reoccupies
(def old2 (sorted-map "a" (file-e) "e" (dir-e)))
(def desired2 (-> old2
                  (editor/move "a" "d")
                  (editor/move "e" "a")
                  (editor/write-content "a/b" "content")))

(def results
  (doall (for [[label old desired] [["reproducer 1 (mv a c; write a; write a)" old1 desired1]
                                    ["reproducer 2 (mv a d; mv e a; write a/b)" old2 desired2]]]
           (let [r (converges? old desired)]
             (println (if (:ok r) "PASS" "FAIL") "—" label)
             (println "  plan:" (pr-str (mapv #(select-keys % [:op :path :from :to]) (:plan r))))
             (when-not (:ok r)
               (println "  desired:" (pr-str desired))
               (println "  got    :" (pr-str (:got r))))
             r))))

(if (every? :ok results)
  (do (println "OK: both reproducers converge under simulate — #22 does not reproduce") (System/exit 0))
  (do (println "BUG: non-convergent plan — #22 reproduces") (System/exit 1)))
