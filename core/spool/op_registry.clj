(ns spool.op-registry
  "The single source of truth for per-op facts about the clojure.core operations
  the compiler special-cases. One entry per op name; every fact table the back
  end and the passes need is DERIVED from it here, so a fact is edited in one
  place and the mirrors can't drift.

  A leaf namespace: it depends only on clojure.core, and both spool.backend-scheme
  and the spool.passes.* namespaces require it. It loads before them.

  Entry fields:
    :call    Scheme proc emitted for a CALL-position use (bare head). Its presence
             is what makes an op a `native-op` — the emitter lowers it inline, so
             the analyzer can resolve the name to an unbound-rooted clojure.core
             var (host-contract.ss declares them; manifest-check.sh pins that list
             to native-ops).
    :value   Scheme proc for a VALUE-position use ((map + xs)); defaults to :call.
             REQUIRED when the :call name is a Scheme MACRO rather than a
             procedure (the arithmetic ops, and the spliced predicates in
             values.ss): a macro name in value position is a compile error on
             Gambit and a variable transformer at best on Chez, so these name
             their <proc>-fn twin here.
    :dbl     flonum fast-path proc (^double contagion) — emit-numeric splices it.
    :lng     fixnum fast-path proc (^long). `/` has none (long/long is a Ratio).
    :bd      BigDecimal fast-path proc.
    :bool?   the emitted proc(s) return a genuine Scheme boolean, so an :if test
             built from one needs no spool-truthy? wrapper.
    :arity   predicate on the call's arg count — a use of another arity is not
             lowered (falls back to a var call).
    :fixed   {arg-count -> specialized proc} for a hot fixed arity.

  Classifier facts (booleans) used by the type/inference/fold passes. Each was
  formerly a hand-maintained set in a separate namespace; the value in each
  comment names the mirror it replaces:
    :dbl-contagion?  arithmetic op that yields a flonum under double contagion
                     across fn boundaries (types/dbl-arith-ops). min/max are OUT:
                     they return an operand unchanged, so contagion would change
                     its type ((min 2.5 1) must stay 1). Comparisons are OUT
                     (bool result).
    :num-result?     result is provably a number (lattice/num-ret-fns).
    :num-args?       every argument must be a number (check/num-ops).
    :pure?           pure AND total — never throws on a legal input, so a fold may
                     duplicate or discard the call (inline/pure-fns). `/`/quot/rem/
                     mod throw on a zero divisor and are OUT; even?/odd? throw on a
                     non-integer and are OUT.
    :foldable?       a seed-tier pure numeric fn that constant-folds at compile
                     time (fold/foldable's key set). min/max/abs are OUT: they live
                     in a later core tier that isn't loaded when fold loads.")

(def op-registry
  ;; arithmetic
  {"+"   {:call "spool-n+"    :value "spool-add"   :dbl "fl+"  :lng "spool-l+"    :bd "jbd-add"
          :arg1-identity? true :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "-"   {:call "spool-n-"    :value "spool-sub"   :dbl "fl-"  :lng "spool-l-"    :bd "jbd-sub"
          :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "*"   {:call "spool-n*"    :value "spool-mul"   :dbl "fl*"  :lng "spool-l*"    :bd "jbd-mul"
          :arg1-identity? true :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "/"   {:call "spool-n-div" :value "spool-div"   :dbl "fl/"                   :bd "jbd-div"
          :dbl-contagion? true :num-result? true :num-args? true :foldable? true}
   ;; comparisons: vacuously true at arity 1 and don't inspect the arg, but
   ;; Scheme's < demands a number even there — cmp1-ops special-cases that.
   "<"   {:cmp1? true :arity #(>= % 1) :call "spool-n<"   :value "spool-lt" :bool? true
          :dbl "fl<?"  :lng "spool-l<"  :bd "jbd-lt?" :pure? true :foldable? true}
   ">"   {:cmp1? true :arity #(>= % 1) :call "spool-n>"   :value "spool-gt" :bool? true
          :dbl "fl>?"  :lng "spool-l>"  :bd "jbd-gt?" :pure? true :foldable? true}
   "<="  {:cmp1? true :arity #(>= % 1) :call "spool-n<="  :value "spool-le" :bool? true
          :dbl "fl<=?" :lng "spool-l<=" :bd "jbd-le?" :pure? true :foldable? true}
   ">="  {:cmp1? true :arity #(>= % 1) :call "spool-n>="  :value "spool-ge" :bool? true
          :dbl "fl>=?" :lng "spool-l>=" :bd "jbd-ge?" :pure? true :foldable? true}
   "="   {:call "spool=" :bool? true :arity #(>= % 2)
          :fixed {2 "spool=2"} :dbl "fl=?" :lng "spool-l=" :pure? true :foldable? true}
   "=="  {:cmp1? true :call "spool-num-equiv" :bool? true :fixed {2 "spool-num-equiv2"}
          :dbl "fl=?" :lng "spool-l="}
   "not=" {:pure? true}                ; not a native op; pure classifier only
   "inc" {:call "spool-n-inc" :value "spool-inc" :arity #(= % 1)
          :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "dec" {:call "spool-n-dec" :value "spool-dec" :arity #(= % 1)
          :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "not" {:call "spool-not" :value "spool-not-fn" :arity #(= % 1) :bool? true :pure? true}
   "min" {:call "spool-n-min" :value "spool-min"
          :dbl "flmin" :lng "spool-l-min" :bd "jbd-min"
          :arg1-identity? true :num-result? true :num-args? true :pure? true}
   "max" {:call "spool-n-max" :value "spool-max"
          :dbl "flmax" :lng "spool-l-max" :bd "jbd-max"
          :arg1-identity? true :num-result? true :num-args? true :pure? true}
   "abs" {:num-result? true :num-args? true :pure? true}  ; overlay fn, not a native op
   ;; no :bd — there is no jbd-mod. The bigdec kind is only assigned to quot/rem
   ;; (passes.numeric bd-result-kind), so a "jbd-mod" here never reached emission;
   ;; it did reach registry-emitted-names, reserving a name nothing defines and
   ;; arming the pass to emit an unbound identifier the day mod joined that set.
   ;; Bigdec mod goes through the generic spool-mod, which is already bigdec-aware.
   "mod"   {:call "spool-mod"  :arity #(= % 2)
            :lng "spool-l-mod"
            :num-result? true :num-args? true :foldable? true}
   "rem"   {:call "spool-rem"  :arity #(= % 2)
            :lng "spool-l-rem"  :bd "jbd-rem"
            :num-result? true :num-args? true :foldable? true}
   "quot"  {:call "spool-quot" :arity #(= % 2)
            :lng "spool-l-quot" :bd "jbd-quot"
            :num-result? true :num-args? true :foldable? true}
   ;; The unchecked family lowers to its runtime helpers directly. Before, only a
   ;; proven-:long operand pair reached spool-uncadd2 (via :lng); every other call
   ;; was var-deref + spool-invoke + the variadic rest-list fold — 29 ns against
   ;; 3.6 for + on the same operands, and the hinted-Clojure idiom libraries
   ;; write (unchecked-inc on a loop counter, unchecked-add on an accumulator) is
   ;; exactly what paid it. :lng keeps the proven-long path on the same WRAPPING
   ;; helpers (never the raising fx ops); :dbl is the same flonum op as +/-/*:
   ;; unchecked-* wrap only longs and are ordinary arithmetic on a flonum operand,
   ;; so a proven-double pair unboxes too. add/subtract/multiply take exactly two
   ;; args, as on the JVM, where each has a single [x y] arity; (+ a b c) under
   ;; *unchecked-math* becomes nested pairs (spool.analyzer.interop).
   "unchecked-add"      {:call "spool-uncadd2" :arity #(= % 2)
                         :lng "spool-uncadd2" :dbl "fl+"
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-subtract" {:call "spool-uncsub2" :arity #(= % 2)
                         :lng "spool-uncsub2" :dbl "fl-"
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-multiply" {:call "spool-uncmul2" :arity #(= % 2)
                         :lng "spool-uncmul2" :dbl "fl*"
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-inc"      {:call "spool-uncinc" :arity #(= % 1)
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-dec"      {:call "spool-uncdec" :arity #(= % 1)
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-negate"   {:call "spool-uncneg" :arity #(= % 1)
                         :dbl-contagion? true :num-result? true :num-args? true}
   ;; The -int family wraps to 32 bits. Fixed arity only, as on the JVM: any
   ;; other arity isn't lowered and raises through the var. The result is always
   ;; an int-range integer, so no :dbl and no contagion.
   "unchecked-add-int"       {:call "spool-uncaddi2" :arity #(= % 2) :lng "spool-uncaddi2"
                              :num-result? true}
   "unchecked-subtract-int"  {:call "spool-uncsubi2" :arity #(= % 2) :lng "spool-uncsubi2"
                              :num-result? true}
   "unchecked-multiply-int"  {:call "spool-uncmuli2" :arity #(= % 2) :lng "spool-uncmuli2"
                              :num-result? true}
   "unchecked-divide-int"    {:call "spool-uncdivi2" :arity #(= % 2) :lng "spool-uncdivi2"
                              :num-result? true}
   "unchecked-remainder-int" {:call "spool-uncremi2" :arity #(= % 2) :lng "spool-uncremi2"
                              :num-result? true}
   "unchecked-inc-int"       {:call "spool-uncinci" :arity #(= % 1) :num-result? true}
   "unchecked-dec-int"       {:call "spool-uncdeci" :arity #(= % 1) :num-result? true}
   "unchecked-negate-int"    {:call "spool-uncnegi" :arity #(= % 1) :num-result? true}
   ;; Their *unchecked-math* twins: private names the analyzer rewrites an -int
   ;; call to in such a file (spool.analyzer.interop/unchecked-arith). The ops
   ;; above cast each operand with RT.intCast's range check, as the JVM compiler
   ;; does by default; these wrap each operand to 32 bits instead, as its
   ;; uncheckedIntCast does under *unchecked-math*.
   "__unchecked-add-int"       {:call "spool-uncaddi2w" :arity #(= % 2) :lng "spool-uncaddi2w"
                                :num-result? true}
   "__unchecked-subtract-int"  {:call "spool-uncsubi2w" :arity #(= % 2) :lng "spool-uncsubi2w"
                                :num-result? true}
   "__unchecked-multiply-int"  {:call "spool-uncmuli2w" :arity #(= % 2) :lng "spool-uncmuli2w"
                                :num-result? true}
   "__unchecked-divide-int"    {:call "spool-uncdivi2w" :arity #(= % 2) :lng "spool-uncdivi2w"
                                :num-result? true}
   "__unchecked-remainder-int" {:call "spool-uncremi2w" :arity #(= % 2) :lng "spool-uncremi2w"
                                :num-result? true}
   "__unchecked-inc-int"       {:call "spool-uncinciw" :arity #(= % 1) :num-result? true}
   "__unchecked-dec-int"       {:call "spool-uncdeciw" :arity #(= % 1) :num-result? true}
   "__unchecked-negate-int"    {:call "spool-uncnegiw" :arity #(= % 1) :num-result? true}
   ;; collections
   "vector"      {:call "spool-vector"}
   "hash-map"    {:call "spool-hash-map-fn"}
   "hash-set"    {:call "spool-hash-set"}
   "conj"        {:call "spool-conj"    :arity #(>= % 1) :fixed {2 "spool-conj2"}}
   "get"         {:call "spool-get"     :arity #(or (= % 2) (= % 3)) :pure? true}
   ;; Reads a deftype/defrecord's DECLARED slot, bypassing the get path — the
   ;; deftype macro binds each immutable field with it. Not a public name: a
   ;; type declaring clojure.lang.ILookup answers get through its own valAt, and
   ;; a method body reading its own fields through get would re-enter that valAt
   ;; on every entry. Cheaper than get too — straight to the slot, no type
   ;; cascade. (records.ss jrec-field / clojure.core/__deftype-field.)
   "__deftype-field" {:call "jrec-field" :arity #(= % 2) :pure? true}
   ;; The same reads with the field's place in the type, [index field-count], as
   ;; the deftype macro now writes them; the back end open-codes them as the slot
   ;; accessor inside a def (backend_scheme.clj emit-deftype-slot-read), and this
   ;; is the call everywhere else. An immutable field's read is pure; a mutable
   ;; field's live read and the write are not.
   "__deftype-slot" {:call "jrec-slot-read" :arity #(= % 4) :pure? true}
   "__deftype-mutable-slot" {:call "jrec-slot-read" :arity #(= % 4)}
   "__deftype-slot-set!" {:call "jrec-slot-write!" :arity #(= % 5)}
   "nth"         {:call "spool-nth"     :arity #(or (= % 2) (= % 3))}
   "count"       {:call "spool-count"   :arity #(= % 1) :num-result? true}
   "assoc"       {:call "spool-assoc"   :arity #(and (>= % 3) (odd? %))
                  :fixed {3 "spool-assoc3"}}
   "dissoc"      {:call "spool-dissoc"  :arity #(>= % 1) :fixed {2 "spool-dissoc2"}}
   "contains?"   {:call "spool-contains?" :arity #(= % 2) :bool? true}
   ;; :inline-only? — spool-find2 answers for the native map and hands everything
   ;; else to clojure.core/find-other, so it is only the 2-arity call form; a
   ;; value-position `find` still resolves to the overlay var.
   "find"        {:call "spool-find2"  :arity #(= % 2) :inline-only? true}
   ;; The two halves of every `lazy-seq` form (00-syntax.clj): the node over the
   ;; thunk, and the body's answer as a seq. Not public names -- the macro's
   ;; expansion is their only caller -- so nothing rebinds them, and through their
   ;; vars they cost a deref and a generic invoke each, on every element of every
   ;; lazy-seq walk (lazy-bridge.ss).
   "make-lazy-seq" {:call "spool-make-lazy-seq/once" :arity #(= % 1)}
   "coll->cells"   {:call "spool-coll->cells" :arity #(= % 1)}
   ;; Asked of every element by the lazy-seq fns that keep a chunked source
   ;; chunked (keep, keep-indexed, ...); through the var it cost a deref and a
   ;; generic invoke each time. The overlay's placeholder (21-coll.clj) still binds
   ;; the var until post-prelude.ss re-asserts it.
   "chunked-seq?"  {:call "na-chunked-seq?" :arity #(= % 1) :bool? true :pure? true}
   ;; doseq's chunk walk (00-syntax.clj, natives-transduce.ss): its expansion is
   ;; their only caller, so nothing rebinds them, and through their vars each
   ;; step would pay a deref and a generic invoke
   "__chunk-vec"   {:call "doseq-chunk-vec" :arity #(= % 1)}
   "__chunk-start" {:call "doseq-chunk-start" :arity #(= % 1) :num-result? true}
   "__chunk-end"   {:call "doseq-chunk-end" :arity #(= % 1) :num-result? true}
   "__chunk-after" {:call "doseq-chunk-after" :arity #(= % 1)}
   "__chunk-nth"   {:call "doseq-chunk-nth" :arity #(= % 2)}
   "empty?"      {:call "spool-empty?"   :arity #(= % 1) :bool? true}
   "peek"        {:call "spool-peek"    :arity #(= % 1)}
   "pop"         {:call "spool-pop"     :arity #(= % 1)}
   ;; deref is deliberately NOT here. A lowered op bypasses its var for good, and
   ;; clojure.core/deref is a var libraries rebind: glimmer.ratom replaces it so
   ;; @ tracks a reactive cell that is no atom, and delegates to the captured
   ;; original for everything else — which is what the JVM's plain var call
   ;; lets it do. Lowered, every @ in a built app called spool-deref past the
   ;; rebind and died with "cannot be cast to java.util.concurrent.Future". The
   ;; atom-first case-lambda in atoms.ss is where @ on an atom is cheap; a built
   ;; app still direct-calls it as an unlinked seed var (host-contract.ss
   ;; seed-callable?, root hoisted at load), so what a site pays here is the
   ;; var-cell deref + invoke of `spool run` only.
   ;; Java arrays: the hot 1-dim forms lower to the native array-aware ops
   ;; (aget->spool-nth, alength->spool-count) and a write helper (aset->spool-aset3),
   ;; skipping the clojure.core overlay's var-deref + reduce/seq alloc. Multi-dim
   ;; (aget arity >=3 / aset arity >=4) falls back to that overlay (2D corpus test).
   ;; :inline-only? — the :call proc is valid ONLY at the native arity, so it must
   ;; NOT alias the op in value position / at other arities (spool-nth's 3-arg form is
   ;; nth-with-default, not multi-dim aget). Excluded from core-value-procs so those
   ;; uses fall back to the clojure.core overlay var (the multi-dim walker).
   "aget"    {:call "spool-nth"    :arity #(= % 2) :inline-only? true}
   "aset"    {:call "spool-aset3"  :arity #(= % 3) :inline-only? true}
   "alength" {:call "spool-alength" :arity #(= % 1) :num-result? true}
   ;; seq
   "first"   {:call "spool-first"   :arity #(= % 1)}
   "rest"    {:call "spool-rest"    :arity #(= % 1)}
   "next"    {:call "spool-next"    :arity #(= % 1)}
   "seq"     {:call "spool-seq"     :arity #(= % 1)}
   "cons"    {:call "spool-cons"    :arity #(= % 2)}
   "list"    {:call "spool-list"}
   "reverse" {:call "spool-reverse" :arity #(= % 1)}
   "last"    {:call "spool-last"    :arity #(= % 1)}
   "map"     {:call "spool-map"     :arity #(>= % 2)}
   "filter"  {:call "spool-filter"  :arity #(= % 2)}
   "remove"  {:call "spool-remove"  :arity #(= % 2)}
   "reduce"  {:call "spool-reduce"  :arity #(or (= % 2) (= % 3))}
   "reduce-kv" {:call "spool-reduce-kv" :arity #(= % 3)}
   "into"    {:call "spool-into"    :arity #(= % 2)}
   "concat"  {:call "spool-concat"}
   "apply"   {:call "spool-apply"   :arity #(>= % 2)}
   "range"   {:call "spool-range"   :arity #(and (>= % 0) (<= % 3))}
   "take"    {:call "spool-take"    :arity #(= % 2)}
   "drop"    {:call "spool-drop"    :arity #(= % 2)}
   "keys"    {:call "spool-keys"    :arity #(= % 1)}
   "vals"    {:call "spool-vals"    :arity #(= % 1)}
   ;; predicates
   "even?"    {:call "spool-even?"  :arity #(= % 1) :bool? true}
   "odd?"     {:call "spool-odd?"   :arity #(= % 1) :bool? true}
   "pos?"     {:call "spool-pos?"   :arity #(= % 1) :bool? true :bd "jbd-pos?" :pure? true}
   "neg?"     {:call "spool-neg?"   :arity #(= % 1) :bool? true :bd "jbd-neg?" :pure? true}
   "zero?"    {:call "spool-zero?"  :arity #(= % 1) :bool? true :bd "jbd-zero?" :pure? true}
   "identity" {:call "spool-identity" :value "spool-identity-fn" :arity #(= % 1)}
   "nil?"     {:call "spool-nil?"   :value "spool-nil?-fn"   :arity #(= % 1) :bool? true :pure? true}
   "some?"    {:call "spool-some?"  :value "spool-some?-fn"  :arity #(= % 1) :bool? true :pure? true}
   ;; double? is flonum? (host/chez/predicates.ss). Native, like nil?/some?, because
   ;; the numeric pass narrows a local it tests to :double and runs unsafe fl ops
   ;; on it in the guarded branch (spool.passes.fold/truthy-type-tests): the test
   ;; must be the host predicate, not whatever the var holds.
   "double?"  {:call "spool-double?" :arity #(= % 1) :bool? true :pure? true}
   ;; the reference inlines identical? (:inline -> Util/identical); a var call
   ;; here cost ~100ns per use in cell-less seed code (true?/false?/boolean?).
   "identical?" {:call "spool-identical?" :value "spool-identical?-fn" :arity #(= % 2) :bool? true :pure? true}
   "ex-info"  {:call "spool-ex-info" :arity #(or (= % 2) (= % 3))}
   ;; bit ops emit a direct call to their helper instead of var-deref + the
   ;; variadic overlay. The helpers coerce through ->int, which rejects a
   ;; non-integer operand with the JVM's IllegalArgumentException; the raw Chez
   ;; bitwise primitives were inlined here instead, and their error escaped with
   ;; no class, so the same call was catchable in value position and not in call
   ;; position. and/or/xor get strict min-2 twins as their VALUE (the 2-arg
   ;; helpers are exactly 2-arg); bit-and-not is left to its overlay: its only
   ;; Scheme impl is 2-arg, so a value-position arity-3 use (via the variadic
   ;; overlay) would mis-emit.
   "bit-and"                 {:call "spool-bit-and"  :value "spool-bit-and*" :arity #(= % 2)
                              :num-result? true :num-args? true :pure? true :foldable? true}
   "bit-or"                  {:call "spool-bit-or"   :value "spool-bit-or*"  :arity #(= % 2)
                              :num-result? true :num-args? true :pure? true :foldable? true}
   "bit-xor"                 {:call "spool-bit-xor"  :value "spool-bit-xor*" :arity #(= % 2)
                              :num-result? true :num-args? true :pure? true :foldable? true}
   "bit-not"                 {:call "spool-bit-not"  :arity #(= % 1) :num-args? true}
   "bit-shift-left"          {:call "spool-bit-shift-left"          :arity #(= % 2) :num-args? true}
   "bit-shift-right"         {:call "spool-bit-shift-right"         :arity #(= % 2) :num-args? true}
   "unsigned-bit-shift-right" {:call "spool-unsigned-bit-shift-right" :arity #(= % 2)}
   ;; positional protocol-method dispatch (defprotocol-emitted shims) — bind
   ;; directly to the records.ss entry points so a protocol call doesn't
   ;; var-deref. Emitted bare (call name == op name).
   "protocol-dispatch1" {:call "protocol-dispatch1" :arity #(= % 3)}
   "protocol-dispatch2" {:call "protocol-dispatch2" :arity #(= % 4)}
   "protocol-dispatch3" {:call "protocol-dispatch3" :arity #(= % 5)}})

;; --- derived accessor tables (edit per-op facts above, not here) -------------
(def native-ops
  (into {} (keep (fn [[op spec]] (when (:call spec) [op (:call spec)]))) op-registry))
(def core-value-procs
  (into {} (keep (fn [[op spec]]
                   (when (and (:call spec) (not (:inline-only? spec)))
                     [op (or (:value spec) (:call spec))]))
                 op-registry)))
;; Native-op Scheme procedures that return a genuine Scheme boolean, so an :if
;; test built from them needs no spool-truthy? wrapper. Covers every proc a :bool?
;; op can emit — its :call name plus each :fixed helper — so spool=2 is covered.
(def bool-returning-ops
  (into #{}
        (for [[_ spec] op-registry
              :when (:bool? spec)
              proc (cons (:call spec) (vals (:fixed spec)))
              :when proc]
          proc)))
(def op-arity
  (into {} (keep (fn [[op spec]] (when (:arity spec) [op (:arity spec)]))) op-registry))
(def fixed-arity-ops
  (into {} (keep (fn [[op spec]] (when (:fixed spec) [op (:fixed spec)]))) op-registry))
(def dbl-ops
  (into {} (keep (fn [[op spec]] (when (:dbl spec) [op (:dbl spec)]))) op-registry))
(def lng-ops
  (into {} (keep (fn [[op spec]] (when (:lng spec) [op (:lng spec)]))) op-registry))
(def bd-ops
  (into {} (keep (fn [[op spec]] (when (:bd spec) [op (:bd spec)]))) op-registry))

;; spool's comparison ops are vacuously true at arity 1 and DON'T inspect the arg
;; (< > <= >= ==, marked :cmp1?; = is not one of them); Scheme's < demands a
;; number even at arity 1. They are marked rather than told apart by a missing
;; :arity: each now has one, so (<) reaches the var and its ArityException names
;; clojure.core/< as the reference's does.
(def cmp1-ops
  (into #{} (keep (fn [[_ spec]] (when (:cmp1? spec) (:call spec))))
        op-registry))

;; Every bare Scheme identifier the registry drives the back end to emit — each
;; :call/:dbl/:lng/:value/:bd name plus each :fixed helper. The back end unions
;; this with its own closed set of runtime helpers for the local-shadow guard.
(def registry-emitted-names
  (into #{}
        (comp (mapcat (fn [[_ spec]]
                        (keep identity
                              (concat [(:call spec) (:dbl spec) (:lng spec)
                                       (:value spec) (:bd spec)]
                                      (vals (:fixed spec))))))
              (remove nil?))
        op-registry))

;; --- classifier op-name sets (each replaces a hand-list in a pass) -----------
(defn- keys-with [flag] (into #{} (keep (fn [[op spec]] (when (flag spec) op))) op-registry))

;; types/dbl-arith-ops: arithmetic ops that yield a flonum under double contagion.
(def dbl-arith-ops (keys-with :dbl-contagion?))
;; lattice/num-ret-fns: ops whose result is provably a number — at arity 2 and up
;; for the arg1-identity ops below.
(def num-result-ops (keys-with :num-result?))
;; Ops whose 1-arg call answers its argument unchanged, number or not, as the
;; JVM's do: (+ nil) and (* nil) are nil, (min "s") is "s". So at arity 1 the
;; result has the argument's type (not :num), and a non-number argument is no
;; error for the checker. Found by the return-type gate (test/chez/rettype-test.ss).
(def arg1-identity-ops (keys-with :arg1-identity?))
;; check/num-ops: ops that require every argument to be a number.
(def num-arg-ops (keys-with :num-args?))
;; inline/pure-fns: pure AND total ops (a fold may duplicate or discard them).
(def pure-ops (keys-with :pure?))
;; fold/foldable's key set: seed-tier pure numeric fns that constant-fold.
(def foldable-ops (keys-with :foldable?))

;; --- the current compilation unit ------------------------------------------
;; A pointer to the unit the back end is emitting with, held in this leaf so both
;; the back end and the passes (spool.passes.inline, which the back end can't
;; require without a cycle) reach the same emit-session state (the mode flags,
;; record-ctor shapes, gensym counter, cache cells — all fields on the unit). Read
;; in VALUE position only (@op-registry/current-unit-box, or as a reset! arg): a
;; 0-arg qualified CALL to a fn here would be misread by the mint analyzer as a
;; Class/staticField access, so this stays a bare atom, not an accessor fn.
(def current-unit-box (atom nil))
