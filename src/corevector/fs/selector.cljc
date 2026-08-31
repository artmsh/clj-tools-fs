(ns corevector.fs.selector
  "Selector AST -> predicate compiler. Pure, zero-dep, zero IO: operates on
  `[path entry]` pairs already in hand (typically from a `corevector.fs`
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
  `corevector.fs/select` resolves it (via `corevector.fs.folding`) and
  passes the concrete mode down — see art/corevector-fs#29.

  `compile-selector` takes an AST and an opts map (`{:case :sensitive}` —
  `:sensitive` (default, exact match), `:ascii` (ASCII-only case-folded
  match), or `:unicode` (see `corevector.fs.selector/fold-unicode`, only
  meaningful where the host runtime supports it — plug in via opts, not
  auto-detected, since selector.cljc must stay host-free) and returns a
  predicate fn of `[path entry]`."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------
;; glob -> regex

(defn- glob-char->regex [c]
  (cond
    (#{\. \+ \( \) \| \^ \$} c) (str "\\" c)
    :else (str c)))

(defn glob->regex-source
  "Hand-written glob compiler. Supports `*` (any run, not crossing `/`),
  `**` (any run, crosses `/` — `**/x` also matches bare `x`, the common
  \"zero or more directories\" convention), `?` (one char, not `/`),
  `{a,b,c}` alternation (no nesting), and `[...]`/`[!...]` character
  classes. No external regex-dialect dependency — the output is a plain
  regex source string, compiled with the host runtime's own `re-pattern`."
  [pattern]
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
                (recur (inc i) (.append out (glob-char->regex c)))
                (let [alts (str/split (subs pattern (inc i) close) #",")]
                  (recur (inc close)
                         (.append out (str "(?:" (str/join "|" (map #(str/join (map glob-char->regex %)) alts)) ")"))))))

            (= c \[)
            (let [close (str/index-of pattern "]" (inc i))]
              (if (nil? close)
                (recur (inc i) (.append out (glob-char->regex c)))
                (let [body (subs pattern (inc i) close)
                      body (if (str/starts-with? body "!") (str "^" (subs body 1)) body)]
                  (recur (inc close) (.append out (str "[" body "]"))))))

            :else
            (recur (inc i) (.append out (glob-char->regex c)))))))))

(defn glob->pred
  "Compile glob `pattern` to a predicate fn of one path string. `case-mode`:
  `:sensitive` (default), `:ascii`, or `:unicode` (caller-supplied fold fn
  required — see `compile-selector`'s opts)."
  ([pattern] (glob->pred pattern {}))
  ([pattern {:keys [case-mode fold] :or {case-mode :sensitive}}]
   (let [re (re-pattern (str "^" (glob->regex-source pattern) "$"))
         fold-fn (case case-mode
                   :sensitive identity
                   :ascii (fn [^String s] (str/lower-case s))
                   :unicode (or fold str/lower-case))
         re (if (= case-mode :sensitive) re (re-pattern (str "^" (fold-fn (glob->regex-source pattern)) "$")))]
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
                 :prefix (let [prefix (first args)]
                           (fn [[path _]] (or (= path prefix)
                                               (str/starts-with? path (str prefix "/")))))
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
  "Filter `entries` (a seq of `[path entry]` pairs — `(corevector.fs/entries
  snap)` typically) by selector AST `ast`. Returns a seq of `[path entry]`."
  ([entries ast] (select entries ast {}))
  ([entries ast opts]
   (filter (compile-selector ast opts) entries)))
