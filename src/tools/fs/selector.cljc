(ns tools.fs.selector
  "Selector AST -> predicate compiler. Pure, zero-dep, zero IO: operates on
  `[path entry]` pairs already in hand (typically from a `tools.fs`
  snapshot), never touches a filesystem itself.

  AST grammar (canonical form; everything else — sugar, if any is ever
  added — expands to this):

    [:and sel*]              [:or sel*]              [:not sel]
    [:glob pattern]           ; matches `path` against a shell glob
    [:prefix s]                [:file] [:dir] [:symlink] [:other]
    [:> attr n]  [:< attr n]  [:>= attr n]  [:<= attr n]  [:= attr n]
                               ; attr in #{:size :mtime-ms}
    [:depth n]                 ; path has exactly n path-separator-delimited
                                ; segments (0 for a direct child of the
                                ; snapshot root)

  `:case-mode :auto` is deliberately *not* accepted here: resolving it
  means probing a real volume, and this namespace stays host-free.
  `tools.fs/select` resolves it (via `tools.fs.folding`) and
  passes the concrete mode down — see art/clj-tools-fs#29.

  `compile-selector` takes an AST and an opts map (`{:case :sensitive}` —
  `:sensitive` (default, exact match), `:ascii` (ASCII-only case-folded
  match), or `:unicode` (see `tools.fs.selector/fold-unicode`, only
  meaningful where the host runtime supports it — plug in via opts, not
  auto-detected, since selector.cljc must stay host-free) and returns a
  predicate fn of `[path entry]`."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------
;; glob -> regex

(defn- glob-char->regex
  "One *literal* glob character as regex source. `fold` (identity unless
  the selector is case-folding) is applied to the character itself, never
  to the escape that wraps it — folding emitted regex syntax is how
  art/clj-tools-fs#32 turned `\\Q` into the illegal escape `\\q`.

  Every regex metacharacter that can reach here is escaped, `\\` included:
  a backslash in a glob is a literal backslash, and passing it through raw
  let the *path*'s regex syntax leak in (`a\\Qb` quoted the rest of the
  pattern rather than matching `a\\Qb`). Escaping is per character of the
  folded result, so a fold that expands one character to several still
  yields legal source."
  [fold c]
  (str/join (map (fn [fc]
                   (if (#{\. \+ \( \) \| \^ \$ \\ \[ \] \{ \} \?  \*} fc)
                     (str "\\" fc)
                     (str fc)))
                 (fold (str c)))))

(defn glob->regex-source
  "Hand-written glob compiler. Supports `*` (any run, not crossing `/`),
  `**` (any run, crosses `/` — `**/x` also matches bare `x`, the common
  \"zero or more directories\" convention), `?` (one char, not `/`),
  `{a,b,c}` alternation (no nesting), and `[...]`/`[!...]` character
  classes. No external regex-dialect dependency — the output is a plain
  regex source string, compiled with the host runtime's own `re-pattern`.

  The 2-arity applies `fold` to the pattern's *literal* characters only —
  the class bodies and alternation branches included — and leaves every
  metacharacter this compiler emits untouched. Folding the finished source
  instead is art/clj-tools-fs#32."
  ([pattern] (glob->regex-source pattern identity))
  ([pattern fold]
  (let [n (count pattern)]
    (loop [i 0, out (StringBuilder.)]
      (if (>= i n)
        (str out)
        (let [c (nth pattern i)]
          (cond
            (and (= c \*) (< (inc i) n) (= (nth pattern (inc i)) \*)
                 (< (+ i 2) n) (= (nth pattern (+ i 2)) \/))
            (recur (+ i 3) (.append out "(?:.*/)?"))

            (and (= c \*) (< (inc i) n) (= (nth pattern (inc i)) \*))
            (recur (+ i 2) (.append out ".*"))

            (= c \*)
            (recur (inc i) (.append out "[^/]*"))

            (= c \?)
            (recur (inc i) (.append out "[^/]"))

            (= c \{)
            (let [close (str/index-of pattern "}" i)]
              (if (nil? close)
                (recur (inc i) (.append out (glob-char->regex fold c)))
                (let [alts (str/split (subs pattern (inc i) close) #",")]
                  ;; Recurse through the same per-character compiler the top
                  ;; level uses, so `*`, `?` and `[...]` inside a `{}` branch
                  ;; compile the same as anywhere else (art/clj-tools-fs#35).
                  (recur (inc close)
                         (.append out (str "(?:" (str/join "|" (map #(glob->regex-source % fold) alts)) ")"))))))

            (= c \[)
            (let [close (str/index-of pattern "]" (inc i))]
              (if (nil? close)
                (recur (inc i) (.append out (glob-char->regex fold c)))
                ;; `!` negation and `-` ranges are class syntax; the rest of
                ;; the body is literal, so only it is folded.
                (let [neg? (str/starts-with? (subs pattern (inc i) close) "!")
                      body (cond-> (subs pattern (inc i) close) neg? (subs 1))
                      body (str (when neg? "^") (fold body))]
                  (recur (inc close) (.append out (str "[" body "]"))))))

            :else
            (recur (inc i) (.append out (glob-char->regex fold c))))))))))

(defn opts->fold-fn
  "`compile-selector`/`glob->pred` opts -> the fold fn for their `:case-mode`.
  Shared by every selector node that compares path literals, so they all
  agree on one `:case-mode` instead of drifting node-by-node (#35)."
  [{:keys [case-mode fold] :or {case-mode :sensitive}}]
  (case case-mode
    :sensitive identity
    :ascii (fn [^String s] (str/lower-case s))
    :unicode (or fold str/lower-case)))

(defn glob->pred
  "Compile glob `pattern` to a predicate fn of one path string. `case-mode`:
  `:sensitive` (default), `:ascii`, or `:unicode` (caller-supplied fold fn
  required — see `compile-selector`'s opts)."
  ([pattern] (glob->pred pattern {}))
  ([pattern opts]
   (let [fold-fn (opts->fold-fn opts)
         ;; The fold goes *into* the compiler, applied to the pattern's
         ;; literals as they are emitted — never over the finished regex
         ;; source, which folds the metacharacters too (#32).
         re (re-pattern (str "^" (glob->regex-source pattern fold-fn) "$"))]
     (fn [path]
       (boolean (re-matches re (fold-fn path)))))))

;; ---------------------------------------------------------------------
;; predicate AST -> predicate fn

(defn- path-depth [path] (count (filter #(= % \/) path)))

(defn- cmp-op [op]
  (case op :> > :< < :>= >= :<= <= := =))

(defn compile-selector
  "AST -> `(fn [[path entry]] bool)`. `opts`: see namespace docstring."
  ([ast] (compile-selector ast {}))
  ([ast opts]
   (letfn [(compile1 [node]
             (let [[tag & args] node]
               (case tag
                 :and (let [preds (mapv compile1 args)]
                        (fn [pe] (every? #(% pe) preds)))
                 :or (let [preds (mapv compile1 args)]
                       (fn [pe] (some #(% pe) preds)))
                 :not (let [pred (compile1 (first args))]
                        (fn [pe] (not (pred pe))))
                 :glob (let [pred (glob->pred (first args) opts)]
                         (fn [[path _]] (pred path)))
                 :prefix (let [fold-fn (opts->fold-fn opts)
                               prefix (fold-fn (first args))]
                           (fn [[path _]]
                             (let [path (fold-fn path)]
                               (or (= path prefix)
                                   (str/starts-with? path (str prefix "/"))))))
                 :file (fn [[_ e]] (= (:type e) :file))
                 :dir (fn [[_ e]] (= (:type e) :dir))
                 :symlink (fn [[_ e]] (= (:type e) :symlink))
                 :other (fn [[_ e]] (= (:type e) :other))
                 :depth (let [n (first args)]
                          (fn [[path _]] (= (path-depth path) n)))
                 (:> :< :>= :<= :=)
                 (let [[attr n] args
                       op (cmp-op tag)]
                   (fn [[_ e]] (op (get e attr) n))))))]
     (compile1 ast))))

(defn select
  "Filter `entries` (a seq of `[path entry]` pairs — `(tools.fs/entries
  snap)` typically) by selector AST `ast`. Returns a seq of `[path entry]`."
  ([entries ast] (select entries ast {}))
  ([entries ast opts]
   (filter (compile-selector ast opts) entries)))
