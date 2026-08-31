(ns corevector.fs.dirspec
  "dirspec: **typed filestores** (art/corevector-fs#7). A spec describes
  what a directory tree is allowed to contain, the way `clojure.spec`'s
  `s/cat` describes what a sequence is allowed to contain — as a regular
  expression, here over a directory's entries in sorted-name order.

      {:entries [:cat [:file \"deps.edn\"]
                      [:? [:file \"README.md\"]]
                      [:* [:file \"*.clj\"]]
                      [:dir \"src\" {:entries [:* [:entry \"*\"]]}]]}

  **Why a regex and not a predicate list.** \"Exactly one `deps.edn`, at
  most one README, any number of `.clj` files\" is a statement about
  *arity and alternation*, and writing it as a bag of predicates loses
  precisely that: nothing stops two `deps.edn`s. A regular language says
  it once and says it exactly. Matching is done by
  corevector-parsers' Brzozowski derivative engine — an **optional
  dependency**, one-way like `corevector.fs.relational`'s: nothing in the
  core requires this namespace, so a consumer who never loads it never
  sees corevector-parsers on the classpath.

  **Entries are the alphabet.** The derivative engine parses strings of
  Unicode scalars, and a directory's entries are not scalars. So each
  directory gets its own alphabet: its sorted entry names are mapped to
  private-use codepoints, a matcher like `[:file \"*.clj\"]` compiles to
  the *choice of the entries it actually matches*, and the whole
  directory becomes one short string to parse. The grammar is therefore
  per-directory and built fresh — the price of using a scalar engine on a
  token language, and cheap at directory sizes.

  **`conform` never throws.** Not \"rarely\": the engine has three ways to
  raise (invalid grammar, `:max-states` exceeded, and — this namespace's
  own limit — a directory with more entries than the private-use area has
  codepoints), and all three are caught and reported as ordinary error
  values. A spec violation is data, not an exception, because the caller
  asking \"does this tree conform?\" is not in an exceptional situation
  when the answer is no.

  Errors come back as a **parallel tree**: a sorted-map keyed by the same
  directory paths the snapshot uses, so an error's location is read the
  same way an entry's is, and an empty map means conformance.

  **`materialize` scaffolds, it does not write.** It returns a plan of
  `fs/mkdir` and `fs/write` ops for `fs/apply!` to run, which keeps this
  namespace zero-IO and testable without a `Host` — the same shape
  `fs/plan-diff` and `fs/reconcile` already have."
  (:require [clojure.string :as str]
            [corevector.fs.plan :as plan]
            [corevector.fs.selector :as selector]
            [corevector.parsers.derivative :as d]))

;; ---------------------------------------------------------------------
;; Spec normalization
;;
;; Every regex form is rewritten to one of five binary/unary primitives
;; before anything else looks at it. Two passes then walk *the normalized
;; form* — one building the grammar, one reading the derivation tree back
;; — and because they recur over the identical structure, the tree a parse
;; returns can be co-walked with the spec that produced it. That
;; correspondence is what makes it possible to say *which* entry satisfied
;; `[:dir \"src\" ...]`, which is in turn what makes recursion into
;; subdirectories possible at all.

(def ^:private matcher-tags #{:file :dir :entry :symlink})

(defn- matcher? [form]
  (and (vector? form) (contains? matcher-tags (first form))))

(declare normalize)

(defn- fold-binary [tag forms zero]
  (cond
    (empty? forms) zero
    (empty? (rest forms)) (normalize (first forms))
    :else [tag (normalize (first forms)) (fold-binary tag (rest forms) zero)]))

(defn- normalize
  "Regex spec -> `[:eps] | [:none] | [:seq a b] | [:or a b] | [:star a] |
  [:m matcher]`. Throws on a form it does not recognize; `conform` catches
  that and reports it as an `:invalid-spec` error rather than raising."
  [form]
  (cond
    (matcher? form) [:m form]
    (not (vector? form)) (throw (ex-info "dirspec: not a spec form" {:form form}))
    :else
    (case (first form)
      :cat (fold-binary :seq (rest form) [:eps])
      :alt (fold-binary :or (rest form) [:none])
      :* [:star (normalize (second form))]
      :+ (let [n (normalize (second form))] [:seq n [:star n]])
      :? [:or (normalize (second form)) [:eps]]
      (throw (ex-info "dirspec: unknown spec form" {:form form})))))

;; ---------------------------------------------------------------------
;; Matchers

(defn- matcher-pred
  "`[tag glob & _] -> (fn [name entry] bool)`. `:entry` matches any type;
  the others require theirs, so `[:file \"src\"]` does not match a
  directory named `src` — a type mismatch is a spec violation, not a
  near-miss."
  [[tag glob]]
  (let [name-ok? (selector/glob->pred glob)
        type-ok? (case tag
                   :entry (constantly true)
                   :file #(= :file (:type %))
                   :dir #(= :dir (:type %))
                   :symlink #(= :symlink (:type %)))]
    (fn [nm entry] (and (name-ok? nm) (type-ok? entry)))))

;; ---------------------------------------------------------------------
;; Per-directory alphabet

(def ^:private pua-start 0xE000)
(def ^:private pua-size 6400)             ; U+E000..U+F8FF

(defn- alphabet
  "Sorted entry names -> `{name scalar}`. The private-use area is finite,
  so a directory with more than `pua-size` entries has no alphabet; that
  is reported as an error rather than silently colliding two names onto
  one codepoint, which would make a spec appear to match entries that are
  not there."
  [names]
  (when (<= (count names) pua-size)
    (reduce (fn [m [i nm]] (assoc m nm (str (char (+ pua-start i)))))
            {}
            (map-indexed (fn [i nm] [i nm]) names))))

;; ---------------------------------------------------------------------
;; Pruning: a matcher no entry satisfies
;;
;; The engine rejects any grammar containing an unreachable branch
;; (`:unreachable-branch`), so `[:empty]` cannot be used as "this matcher
;; matches none of the entries present". That case is instead resolved
;; *before* the grammar is built, by rewriting the normalized spec: a
;; matcher with no candidates becomes `[:none]`, and `[:none]` then
;; propagates by the ordinary laws — it annihilates a sequence, disappears
;; from an alternation, and makes a repetition zero-or-nothing.
;;
;; Pruning is what both later passes walk, so the derivation tree still
;; corresponds structurally to the spec they read: a branch pruned away
;; produced no node, and binds nothing, which is exactly right — it
;; matched nothing.

(defn- prune [norm entries]
  (case (first norm)
    :eps norm
    :none norm
    :m (let [pred (matcher-pred (second norm))]
         (if (some (fn [[nm e]] (pred nm e)) entries) norm [:none]))
    :seq (let [a (prune (nth norm 1) entries)
               b (prune (nth norm 2) entries)]
           (if (or (= [:none] a) (= [:none] b)) [:none] [:seq a b]))
    :or (let [a (prune (nth norm 1) entries)
              b (prune (nth norm 2) entries)]
          (cond (= [:none] a) b
                (= [:none] b) a
                :else [:or a b]))
    :star (let [a (prune (nth norm 1) entries)]
            ;; A repetition of nothing, or of the empty string, is the
            ;; empty string — and `zero-or-more` of a nullable grammar is
            ;; the other shape the engine refuses.
            (if (or (= [:none] a) (= [:eps] a)) [:eps] [:star a]))))

;; ---------------------------------------------------------------------
;; Pruned spec -> grammar

(defn- ->grammar [norm alpha entries]
  (case (first norm)
    :eps (d/epsilon)
    :none (d/empty)
    :seq (d/sequence (->grammar (nth norm 1) alpha entries)
                     (->grammar (nth norm 2) alpha entries))
    :or (d/choice (->grammar (nth norm 1) alpha entries)
                  (->grammar (nth norm 2) alpha entries))
    :star (d/zero-or-more (->grammar (nth norm 1) alpha entries))
    :m (let [pred (matcher-pred (second norm))
             ;; `into []` + `filter`, not `filterv`: clz has no `filterv`
             ;; (verified 2026-08-31).
             hits (into [] (filter (fn [[nm e]] (pred nm e))) entries)]
         (reduce (fn [g [nm _]] (d/choice (d/terminal (get alpha nm)) g))
                 (d/terminal (get alpha (first (peek hits))))
                 (reverse (butlast hits))))))

;; ---------------------------------------------------------------------
;; Derivation tree -> bindings

(defn- first-terminal [tree]
  (case (:tag tree)
    :terminal (:value tree)
    :choice (first-terminal (:child tree))
    :nonterminal (first-terminal (:child tree))
    :sequence (some first-terminal (:children tree))
    :zero-or-more (some first-terminal (:children tree))
    nil))

(defn- bind
  "Co-walk the normalized spec and the derivation tree it produced ->
  `[[matcher entry-name] ...]` in entry order."
  [norm tree decode]
  (case (first norm)
    :eps []
    :none []
    :seq (into (bind (nth norm 1) (first (:children tree)) decode)
               (bind (nth norm 2) (second (:children tree)) decode))
    :or (bind (nth norm (if (= :left (:branch tree)) 1 2)) (:child tree) decode)
    :star (reduce (fn [acc child] (into acc (bind (nth norm 1) child decode)))
                  []
                  (:children tree))
    :m [[(second norm) (decode (first-terminal tree))]]))

;; ---------------------------------------------------------------------
;; conform

(defn- children-of
  "`snapshot -> [[name entry] ...]` for `dir`'s *direct* children, in
  sorted-name order. The snapshot is already sorted by path, so this is a
  filter, not a sort — and the order the spec's regex is written in is
  therefore sorted-name order, which is the one order every host agrees
  on."
  [snap dir]
  (let [prefix (if (= "" dir) "" (str dir "/"))]
    (reduce (fn [acc [p e]]
              (if (and (str/starts-with? p prefix)
                       (not (str/includes? (subs p (count prefix)) "/"))
                       (not= p dir))
                (conj acc [(subs p (count prefix)) e])
                acc))
            []
            snap)))

(defn- join [dir nm] (if (= "" dir) nm (str dir "/" nm)))

(defn- conform-dir
  "One directory. Returns `{:bindings … :errors … :recur …}` — never
  throws; every failure mode the engine has becomes an error entry."
  [snap dir spec opts]
  (let [entries (children-of snap dir)
        names (mapv first entries)
        alpha (alphabet names)]
    (cond
      (nil? alpha)
      {:errors {dir {:reason :alphabet-exhausted :entry-count (count names)
                     :limit pua-size}}}

      :else
      (let [r (try
                (let [norm (prune (normalize (:entries spec)) entries)
                      g (when-not (= [:none] norm)
                          (d/compile-grammar (->grammar norm alpha entries)))
                      input (apply str (map alpha names))
                      tree (when g
                             (if-let [ms (:max-states opts)]
                               (d/parse g input {:max-states ms})
                               (d/parse g input)))]
                  {:norm norm :tree tree})
                (catch Exception e
                  {:thrown e}))]
        (cond
          (:thrown r)
          {:errors {dir {:reason (or (:type (ex-data (:thrown r))) :invalid-spec)
                         :message (ex-message (:thrown r))
                         :entries names}}}

          (nil? (:tree r))
          {:errors {dir {:reason :no-match :entries names :spec (:entries spec)}}}

          :else
          (let [decode (reduce (fn [m [nm s]] (assoc m s nm)) {} alpha)
                bs (bind (:norm r) (:tree r) decode)]
            {:bindings {dir (mapv (fn [[m nm]]
                                    {:name nm :matcher m
                                     :type (:type (get snap (join dir nm)))})
                                  bs)}
             :recur (keep (fn [[m nm]]
                            (when (and (= :dir (first m)) (= 3 (count m)))
                              [(join dir nm) (nth m 2)]))
                          bs)}))))))

(defn conform
  "Check `snap` against `spec`, rooted at `root` (default `\"\"`, the
  snapshot root). **Never throws.** ->

      {:ok? bool
       :bindings {dir-path [{:name :matcher :type} ...]}
       :errors   {dir-path {:reason ... }}}

  both sorted-maps keyed by the same paths the snapshot uses, so the error
  tree is read exactly like the tree it describes. `:reason` is one of
  `:no-match`, `:invalid-spec`, `:alphabet-exhausted`,
  `:corevector.parsers.derivative/state-limit-exceeded`, or
  `:not-a-directory`.

  `opts`: `:max-states`, passed straight through to the engine (per input
  scalar, default 10,000 there). A directory big enough to blow it reports
  a state-limit error like any other violation rather than raising.

  Conformance is checked top-down and a directory whose own entries do not
  match is **not** recursed into: its subdirectory bindings are unknown,
  not conformant, and reporting guesses under a failure would be worse
  than reporting nothing."
  ([snap spec] (conform snap spec "" nil))
  ([snap spec root] (conform snap spec root nil))
  ([snap spec root opts]
   (loop [queue [[root spec]]
          bindings (sorted-map)
          errors (sorted-map)]
     (if (empty? queue)
       {:ok? (empty? errors) :bindings bindings :errors errors}
       (let [[dir sp] (first queue)
             e (get snap dir)]
         (if (and (not= "" dir) (not= :dir (:type e)))
           (recur (rest queue) bindings
                  (assoc errors dir {:reason (if (nil? e) :missing-directory :not-a-directory)
                                     :type (:type e)}))
           (let [{:keys [bindings' errors' recur']}
                 (let [r (conform-dir snap dir sp opts)]
                   {:bindings' (:bindings r) :errors' (:errors r) :recur' (:recur r)})]
             (recur (into (vec (rest queue)) recur')
                    (reduce (fn [m [k v]] (assoc m k v)) bindings bindings')
                    (reduce (fn [m [k v]] (assoc m k v)) errors errors')))))))))

(defn valid?
  "`conform`'s `:ok?`, for the common case where the bindings are not
  wanted. Never throws, for the same reason `conform` doesn't."
  ([snap spec] (:ok? (conform snap spec "" nil)))
  ([snap spec root] (:ok? (conform snap spec root nil)))
  ([snap spec root opts] (:ok? (conform snap spec root opts))))

;; ---------------------------------------------------------------------
;; materialize

(defn- literal?
  "A glob with no metacharacter is a name, and a name is something
  `materialize` can create. Anything else describes a set, and picking one
  member of a set is a decision this namespace declines to make on the
  caller's behalf."
  [glob]
  (not (re-find #"[*?\[\]{}]" glob)))

(defn- materialize-node [norm dir acc]
  (case (first norm)
    :eps acc
    :none acc
    :seq (materialize-node (nth norm 2) dir (materialize-node (nth norm 1) dir acc))
    ;; `[:* x]` is satisfied by nothing, so a skeleton leaves it out and
    ;; says so. (`[:+ x]` normalizes to `[:seq x [:star x]]`, so its one
    ;; mandatory occurrence is still built and only the tail is skipped.)
    :star (update acc :notes conj {:kind :skipped :reason :repetition :spec norm})
    ;; An alternation is not optional: `[:alt a b]` requires exactly one
    ;; of its branches, so building neither would hand back a skeleton
    ;; that is knowably non-conformant. The left branch is taken, matching
    ;; the derivative engine's own documented tie-break (left `choice`
    ;; branches before right), and the choice is recorded rather than
    ;; hidden. `[:? x]` normalizes to `[:or x [:eps]]` — there the empty
    ;; branch *is* a legal answer, and it is the one taken.
    :or (let [[_ a b] norm]
          (if (or (= [:eps] a) (= [:eps] b))
            (update acc :notes conj {:kind :skipped :reason :optional :spec norm})
            (materialize-node a dir
                              (update acc :notes conj
                                      {:kind :chose-left :reason :alternation :spec norm}))))
    :m (let [[tag glob & [sub]] (second norm)]
         (cond
           (not (literal? glob))
           (update acc :notes conj {:kind :skipped :reason :non-literal-glob :glob glob})

           (= :dir tag)
           (let [p (join dir glob)
                 acc (update acc :ops conj (plan/mkdir p))]
             (if sub
               (materialize-node (normalize (:entries sub)) p acc)
               acc))

           (= :file tag)
           (update acc :ops conj (plan/write (join dir glob) ""))

           :else
           (update acc :notes conj {:kind :skipped :reason :unsupported-type :tag tag})))))

(defn materialize
  "Scaffold a spec-conformant skeleton: `spec -> plan`, a vector of ops in
  `fs/canonical-order` for `fs/apply!` to run. **No IO happens here** —
  the plan is a value, which is what lets a skeleton be inspected,
  simulated (`fs/dry-run`) or discarded before anything touches a disk.

  Only what the spec *requires* is built: a mandatory `[:dir …]` becomes
  an `fs/mkdir`, a mandatory `[:file …]` an empty `fs/write`. Everything
  else — optional and repeated pieces, and any matcher whose glob is a
  pattern rather than a name — is skipped and recorded in `notes`, because
  \"which of these would you like\" is the caller's question.

  An alternation is the exception, because it is not optional: `[:alt a
  b]` requires one of its branches, so skipping it would return a
  skeleton that is knowably non-conformant. The left branch is built and
  the choice recorded. That leaves exactly one note that means the result
  will *not* conform — `:non-literal-glob` — so a spec whose matchers are
  all literal names materializes into a tree that conforms to it, however
  many optional, repeated or alternative parts it has.

  Throws on an invalid spec — unlike `conform`, which is asked about
  someone else's tree and answers with data. A spec the caller wrote
  themselves being malformed is a bug in the caller."
  ([spec] (materialize spec ""))
  ([spec root]
   (let [{:keys [ops notes]} (materialize-node (normalize (:entries spec))
                                               root
                                               {:ops [] :notes []})]
     (vary-meta (plan/canonical-order ops) assoc ::notes notes))))

(defn notes
  "What `materialize` left out of the plan it returned, and why (`[]` when
  it built the spec in full)."
  [plan]
  (or (::notes (meta plan)) []))
