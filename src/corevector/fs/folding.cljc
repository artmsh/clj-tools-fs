(ns corevector.fs.folding
  "`:case :auto`: the non-mutating case-folding probe (art/corevector-fs#1
  decision 12, art/corevector-fs#29).

  Decision 12 shipped in two of three parts — `corevector.fs.selector` and
  `corevector.fs.plan/check` take `{:case-mode :sensitive|:ascii|:unicode}`,
  and folding is confined to the conflict-boundary comparator — but nothing
  answered *which* of those modes a given directory actually needs. The JVM
  host says `:folding-tier :probe` for a reason: fold behaviour is a
  property of the mounted volume, not of the OS. An APFS volume can be
  either; a network or external mount below the same tree can differ from
  the root. Guessing is what decision 12 exists to prevent.

  **Non-mutating by construction.** The obvious probe — create `x`, stat
  `X`, unlink — writes into a tree the caller may not have decided to
  touch, and `check` is a zero-IO function. This one only reads: it takes
  names that are *already* in the directory, `lstat`s a differently-cased
  spelling of each, and compares `(dev, ino)` file identity. Two spellings
  that resolve to one file mean the volume folds; a spelling that resolves
  to nothing means it does not. An empty (or all-uncased) directory yields
  `:unknown` — an honest non-answer, never a fabricated one.

  **Every tie breaks toward the wider fold.** Over-folding costs spurious
  `:case-collision` conflicts, which a caller sees and can dismiss.
  Under-folding costs a *missed* collision, which silently loses a file.
  So `:ascii` is reported only when a non-ASCII cased name was actually
  tested and did not fold; an untested Unicode axis — the common case,
  since most directories hold ASCII-only names — reports `:unicode`, and
  the `:evidence` map says which of the two it was.

  **Known limits of the tier vocabulary**, worth stating because the probe
  cannot fix them:

  - The answer is **per-directory**, not per-tree. `resolve-case-mode`
    probes one directory (the root, for `fs/check`); a volume mounted
    below it can fold differently and this will not notice.
  - `:ascii` is implemented upstream (`plan/check`, `selector`) as
    `clojure.string/lower-case`, i.e. `String.toLowerCase()`, which is
    full Unicode lowercasing rather than the ASCII-only fold the name
    suggests. The practical gap between the `:ascii` and `:unicode` tiers
    is therefore narrower than the vocabulary implies.
  - The probe can only ask what its *runtime* can spell. On clz,
    `clojure.string/lower-case` is ASCII-only, so the Unicode axis is
    never testable there and the tier falls back to `:unicode` by the
    tie-breaking rule above — which is harmless, since the fold clz then
    applies is ASCII-wide anyway. Charter decision 12's \":ascii (clz) vs
    :unicode (JVM) capability\", seen from this side.
  - The real remaining APFS hazard is **normalization**, not case: NFC and
    NFD spellings are one file on that volume and two distinct strings
    under any lowercase fold. A case-swap probe cannot see that, and no
    tier in this vocabulary expresses it."
  (:require [clojure.string :as str]
            [corevector.fs.host :as host]))

(def ^:private ascii-letters
  (set (str "abcdefghijklmnopqrstuvwxyz" "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))

(defn- cased?
  "Does this character have a case at all? Compared as one-char strings so
  this stays portable — no codepoint arithmetic."
  [c]
  (let [s (str c)]
    (not= (str/lower-case s) (str/upper-case s))))

(defn- swap-ascii
  "`name` with every ASCII letter's case flipped, or nil if it has none.
  Flipping (rather than lower-casing) keeps the probe honest on names that
  are already all-lower or all-upper."
  [name]
  (when (some ascii-letters name)
    (str/join (map (fn [c]
                     (let [s (str c)]
                       (if (contains? ascii-letters c)
                         (if (= s (str/lower-case s)) (str/upper-case s) (str/lower-case s))
                         s)))
                   name))))

(defn- swap-unicode
  "`name` with its case folded the other way, but only when the name
  carries a *non-ASCII* cased character — the one thing that distinguishes
  the `:unicode` tier from `:ascii`. nil when there is nothing non-ASCII
  and cased to test with."
  [name]
  (when (some #(and (cased? %) (not (contains? ascii-letters %))) name)
    (let [lower (str/lower-case name)
          other (if (= name lower) (str/upper-case name) lower)]
      (when (not= other name) other))))

(defn- identity-of [entry]
  (when entry [(:dev entry) (:ino entry)]))

(defn- verdict-for
  "One candidate's verdict: `:folds`, `:distinct`, or nil (uninformative).

  Two dirents of the same directory that fold to one key are the strongest
  signal available, and it points the *opposite* way from the obvious
  reading: a volume that lists both `a.txt` and `A.txt` as separate files
  with separate `(dev, ino)` demonstrably does not fold. Same key *and*
  same identity is a hardlinked case-pair, which proves nothing either way
  — and is exactly the false positive a bare lstat-and-compare falls for.

  Only when no sibling shares the key does `lstat` decide: a swapped
  spelling that resolves to the same file means the volume folds; one that
  resolves to nothing means it does not."
  [h dir names fold-fn name swapped]
  (let [key (fold-fn name)
        siblings (remove #(= % name) (filter #(= key (fold-fn %)) names))
        self (identity-of (host/lstat h (str dir "/" name)))]
    (cond
      (nil? self) nil                     ; raced away between readdir and lstat
      (seq siblings)
      (when (some (fn [sib]
                    (let [other (identity-of (host/lstat h (str dir "/" sib)))]
                      (and other (not= self other))))
                  siblings)
        :distinct)

      :else
      (let [other (identity-of (host/lstat h (str dir "/" swapped)))]
        (cond
          (nil? other) :distinct
          (= self other) :folds
          :else nil)))))

(defn- axis-verdict
  "Fold the per-candidate verdicts for one axis into `:folds`, `:distinct`
  or `:untested`. `:folds` wins over `:distinct` if they ever disagree —
  the wider answer is the safe one (see the namespace docstring). One
  volume should never produce both: `:distinct` proves sensitivity and
  `:folds` proves folding. This is the safety net for the case where it
  happens anyway — a name created, removed or renamed between `list-dir`
  and the `lstat`s — and it breaks toward the fold rather than toward the
  outcome that loses a file."
  [verdicts]
  (cond
    (some #(= :folds %) verdicts) :folds
    (some #(= :distinct %) verdicts) :distinct
    :else :untested))

(def ^:private max-candidates
  "Cap on names tested per axis. The probe is 2 `lstat`s per candidate and
  every candidate answers the same question, so a handful is as good as a
  thousand on a directory with 100k entries."
  8)

(defn probe
  "Probe directory `dir` (an absolute path, per `Host`) for its case-fold
  behaviour, reading only — no file is created, moved or removed.

  Returns `{:tier :sensitive|:ascii|:unicode|:unknown :evidence {...}
  :dir dir}`, where `:evidence` is `{:ascii v :unicode v}` with each `v`
  one of `:folds`, `:distinct`, `:untested`. `:unknown` means the
  directory offered nothing to test with (empty, or no cased names) —
  callers must handle it rather than default, since either default is
  wrong somewhere.

  `:tier` reads as a `:case-mode` for `plan/check` and `selector`, except
  `:unknown`, which is deliberately not a mode."
  [h dir]
  (let [names (vec (host/list-dir h dir))
        run (fn [swap-fn fold-fn]
              (->> names
                   (keep (fn [n] (when-let [s (swap-fn n)] [n s])))
                   (take max-candidates)
                   (map (fn [[n s]] (verdict-for h dir names fold-fn n s)))
                   (axis-verdict)))
        ;; Both axes fold with `str/lower-case`; what separates them is
        ;; *which names each one is willing to test with* (`swap-unicode`
        ;; only offers names carrying a non-ASCII cased character), which
        ;; is the only distinction a probe can actually observe.
        ascii (run swap-ascii str/lower-case)
        unicode (run swap-unicode str/lower-case)
        evidence {:ascii ascii :unicode unicode}]
    {:dir dir
     :evidence evidence
     :tier (cond
             ;; Any folding evidence at all makes the volume insensitive;
             ;; the only question left is how wide the fold is, and
             ;; "untested" is not evidence of narrowness.
             (or (= :folds ascii) (= :folds unicode))
             (if (= :distinct unicode) :ascii :unicode)

             (= :distinct ascii) :sensitive
             (= :distinct unicode) :sensitive
             :else :unknown)}))

(def default-fold
  "The fold fn `fs/check` supplies when `:auto` resolves to `:unicode` and
  the caller passed no `:fold` of their own. `plan/check` demands one
  explicitly for `:unicode` because it is host-free and refuses to invent a
  fold; `:auto` has already done real IO to earn its answer, so making the
  caller then hand-feed a fold would leave `:auto` unusable out of the box
  on the volume type it most often lands on (a case-folding APFS root).

  It is the runtime's own `clojure.string/lower-case`, which is exactly the
  `:ascii` tier's fold — on the JVM that is `String.toLowerCase()`, full
  Unicode; on clz it is only as wide as clz's own, which is charter
  decision 12's \":ascii (clz) vs :unicode (JVM) capability\" showing
  through. A host with a better fold passes `:fold` and overrides this."
  str/lower-case)

(defn resolve-case-mode
  "Resolve a `:case-mode` opt to a concrete `:sensitive`/`:ascii`/
  `:unicode`. Everything but `:auto` passes straight through untouched, so
  this is safe to call unconditionally on any opts map.

  `:auto` runs `probe` against `dir` — the one IO this whole path does —
  and throws `ex-info` if the probe comes back `:unknown`: there is no
  defaulting that is safe in both directions (guess `:sensitive` on a
  folding volume and a real collision goes undetected; guess `:unicode` on
  a sensitive one and unrelated files are reported as colliding), so the
  caller is told to pass an explicit mode instead of being handed a coin
  flip."
  [case-mode h dir]
  (if (not= case-mode :auto)
    case-mode
    (let [{:keys [tier evidence]} (probe h dir)]
      (if (= tier :unknown)
        (throw (ex-info (str "fs: :case-mode :auto could not determine fold behaviour of " dir
                             " — pass an explicit :case-mode")
                        {:dir dir :tier tier :evidence evidence}))
        tier))))
