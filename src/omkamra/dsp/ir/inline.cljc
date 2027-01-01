(ns omkamra.dsp.ir.inline
  "Inlining and target preparation: what the compiler does to a linked unit before
  a target sees it (D47).

  `uncallable-definition-ids` names what a calling backend must still copy;
  `inline-calls` performs the expansions, renaming a stateful module's locals and
  rebasing its state into the call site's partition (D19), so one composition
  implementation serves the JVM, JavaScript, and Wasm backends;
  `prepare-for-target` decides what one entry on one target needs. Each carries
  its own contract, and `omkamra.dsp.ir` re-exports all three."
  (:require [omkamra.dsp.ir.lowering :as lowering]))

(def ^:private inlining-statement-limit
  "Conservative bound on the statements an expansion may add. Composition is
  inlined, not called, and recursion is rejected at link time, so growth is
  finite; this budget turns a pathological graph into a clear diagnostic rather
  than a runaway artifact."
  20000)

(declare inline-call inline-statement)

(defn- expression-body?
  [statements]
  (and (= 1 (count statements))
       (= :return (:op (first statements)))))

(defn- rename-local
  [renames name]
  (get renames name name))

(defn- rebase-expression
  "Rename a module's locals, substitute its params, and rebase its state.

  Parameter references become the call site's already-hoisted argument values,
  which are pure, so duplicating them is safe. State indices move into the call
  site's partition, and a nested call's base is shifted with them."
  [expr renames substitutions base]
  (case (:op expr)
    :local (or (get substitutions (:name expr))
               (assoc expr :name (rename-local renames (:name expr))))
    :state-load (cond-> (update expr :index + base)
                  (:element-index expr)
                  (update :element-index
                          rebase-expression renames substitutions base))
    :binary (assoc expr
                   :left (rebase-expression (:left expr) renames substitutions base)
                   :right (rebase-expression (:right expr) renames substitutions base))
    :compare (assoc expr
                    :left (rebase-expression (:left expr) renames substitutions base)
                    :right (rebase-expression (:right expr) renames substitutions base))
    :logical (update expr :args
                     #(mapv (fn [a] (rebase-expression a renames substitutions base)) %))
    :bitwise (update expr :args
                     #(mapv (fn [a] (rebase-expression a renames substitutions base)) %))
    :builtin (update expr :args
                     #(mapv (fn [a] (rebase-expression a renames substitutions base)) %))
    :convert (update expr :value rebase-expression renames substitutions base)
    :frame-plus (update expr :offset rebase-expression renames substitutions base)
    :project (update expr :value rebase-expression renames substitutions base)
    :record (update expr :values
                    #(mapv (fn [v] (rebase-expression v renames substitutions base)) %))
    ;; A scratch (`:array-*`) offset is arena-absolute, so only its element
    ;; index can hold locals; a state offset moves into the partition.
    :array-load (cond-> expr
                  (:element-index expr)
                  (update :element-index
                          rebase-expression renames substitutions base))
    :buffer-load (update expr :index rebase-expression renames substitutions base)
    :data-load (update expr :index rebase-expression renames substitutions base)
    :call (cond-> (update expr :args
                          #(mapv (fn [a] (rebase-expression a renames substitutions base)) %))
            (some? (:state-base expr)) (update :state-base + base))
    expr))

(defn- rebase-statement
  [statement renames substitutions base]
  (let [expr #(rebase-expression % renames substitutions base)
        stmt #(rebase-statement % renames substitutions base)]
    (case (:op statement)
      :block (update statement :statements #(mapv stmt %))
      :declare (cond-> (assoc statement :name (rename-local renames (:name statement)))
                 (:init statement) (update :init expr))
      :assign (-> statement
                  (assoc :name (rename-local renames (:name statement)))
                  (update :value expr))
      :expression (update statement :value expr)
      :return (update statement :value expr)
      :buffer-store (update statement :value expr)
      :data-store (-> statement
                      (update :index expr)
                      (update :value expr))
      :state-store (-> statement
                       (update :index + base)
                       (cond-> (:element-index statement)
                         (update :element-index expr))
                       (update :value expr))
      :array-store (-> statement
                       (cond-> (:element-index statement)
                         (update :element-index expr))
                       (update :value expr))
      :if (-> statement
              (update :condition expr)
              (update :then stmt)
              (update :else stmt))
      :while (-> statement
                 (update :condition expr)
                 (update :body stmt))
      statement)))

(defn- inline-value
  "Inline every call in an expression, hoisting the side effects it introduces."
  [expr definitions state]
  (case (:op expr)
    :call (if (contains? (:inline-ids @state) (:function-id expr))
            (inline-call expr definitions state)
            ;; The callee keeps being called (D47). Its arguments still belong
            ;; to the caller, so they are inlined like any other expression of
            ;; the caller's body; the callee receives values.
            (let [args (mapv #(inline-value % definitions state) (:args expr))]
              {:statements (vec (mapcat :statements args))
               :value (assoc expr :args (mapv :value args))}))
    :binary (let [left (inline-value (:left expr) definitions state)
                  right (inline-value (:right expr) definitions state)]
              {:statements (into (:statements left) (:statements right))
               :value (assoc expr :left (:value left) :right (:value right))})
    :compare (let [left (inline-value (:left expr) definitions state)
                   right (inline-value (:right expr) definitions state)]
               {:statements (into (:statements left) (:statements right))
                :value (assoc expr :left (:value left) :right (:value right))})
    :logical (let [args (mapv #(inline-value % definitions state) (:args expr))]
               {:statements (vec (mapcat :statements args))
                :value (assoc expr :args (mapv :value args))})
    :bitwise (let [args (mapv #(inline-value % definitions state) (:args expr))]
               {:statements (vec (mapcat :statements args))
                :value (assoc expr :args (mapv :value args))})
    :builtin (let [args (mapv #(inline-value % definitions state) (:args expr))]
               {:statements (vec (mapcat :statements args))
                :value (assoc expr :args (mapv :value args))})
    :convert (let [value (inline-value (:value expr) definitions state)]
               {:statements (:statements value)
                :value (assoc expr :value (:value value))})
    :project (if (and (= :local (:op (:value expr)))
                      (get-in @state [:records (:name (:value expr))]))
               (if-let [local (get-in @state [:records (:name (:value expr)) (:path expr)])]
                 {:statements []
                  :value {:op :local :name local :type (:type expr)}}
                 (lowering/fail "DSP record value has no such field" {:path (:path expr)}))
               (let [value (inline-value (:value expr) definitions state)]
                 {:statements (:statements value)
                  :value (assoc expr :value (:value value))}))
    :record (let [values (mapv #(inline-value % definitions state) (:values expr))]
              {:statements (vec (mapcat :statements values))
               :value (assoc expr :values (mapv :value values))})
    :frame-plus (let [offset (inline-value (:offset expr) definitions state)]
                  {:statements (:statements offset)
                   :value (assoc expr :offset (:value offset))})
    ;; A buffer load's index is an expression like any other and may hold a
    ;; call; the default branch used to leave it un-inlined (CURRENT_STATUS bug
    ;; 7), unlike `rebase-expression`.
    :buffer-load (let [index (inline-value (:index expr) definitions state)]
                   {:statements (:statements index)
                    :value (assoc expr :index (:value index))})
    :data-load (let [index (inline-value (:index expr) definitions state)]
                 {:statements (:statements index)
                  :value (assoc expr :index (:value index))})
    ;; A state or array load may carry a computed element index, and that index
    ;; is an expression like any other — a call inside it must be inlined too,
    ;; or a target that cannot call keeps an un-inlined one (`§3.2`).
    (:state-load :array-load)
    (if-let [index (:element-index expr)]
      (let [index (inline-value index definitions state)]
        {:statements (:statements index)
         :value (assoc expr :element-index (:value index))})
      {:statements [] :value expr})
    {:statements [] :value expr}))

(defn- inline-call
  [expr definitions state]
  (let [callee (get definitions (:function-id expr))]
    (when-not callee
      (lowering/invalid-ir "DSP call refers to an unlinked function"
                           {:function-id (:function-id expr)}))
    (let [args (mapv #(inline-value % definitions state) (:args expr))
          arg-statements (vec (mapcat :statements args))
          arg-values (mapv :value args)
          substitutions (into {}
                              (map (fn [parameter argument]
                                     [(:name parameter) argument])
                                   (:params callee) arg-values))
          statements (get-in callee [:body :statements])]
      (if (= :void (:return-type callee))
        ;; A `:void` callee has no `:return`: every statement belongs to its
        ;; body, the expansion yields no value, and the caller's `:expression`
        ;; statement is the inlined statements themselves (§3.4).
        (let [base (or (:state-base expr) 0)
              renames (into {}
                            (map (fn [local]
                                   [(:name local)
                                    (symbol (str "inl__"
                                                 (:names (swap! state update :names inc))
                                                 "__" (name (:name local))))]))
                            (:locals callee))
              rewritten (vec (mapcat (fn [node]
                                       (inline-statement
                                        (rebase-statement node renames substitutions base)
                                        definitions state))
                                     statements))]
          (swap! state update :statements + (count rewritten))
          {:statements (into arg-statements rewritten)
           :value nil})
        (if (expression-body? statements)
        ;; State-free callee: substitute its return expression. The partition
        ;; base is still applied, because the expression may call stateful
        ;; modules whose own partitions are relative to this module's base.
          (let [base (or (:state-base expr) 0)
                value (rebase-expression (get-in statements [0 :value]) {}
                                         substitutions base)
                result (inline-value value definitions state)]
            {:statements (into arg-statements (:statements result))
             :value (:value result)})
        ;; A stateful module: rename its locals, rebase its state into this call
        ;; site's partition, and splice its statements in place (D19).
        ;;
        ;; The rename counter is this namespace's own deterministic atom, not
        ;; `names/fresh`: it has to number `inl__<n>__<local>` in call-site
        ;; evaluation order, while `names/fresh` formats only `<prefix><n>` and
        ;; `prepare-for-target` runs after lowering. Replacing it would churn the
        ;; canonical IR snapshots both worlds compare with no determinism gain
        ;; (Note 13).
          (let [base (or (:state-base expr) 0)
                renames (into {}
                              (map (fn [local]
                                     [(:name local)
                                      (symbol (str "inl__"
                                                   (:names (swap! state update :names inc))
                                                   "__" (name (:name local))))]))
                              (:locals callee))
                body-nodes (pop statements)
                return-node (peek statements)
                rewritten (vec (mapcat (fn [node]
                                         (inline-statement
                                          (rebase-statement node renames substitutions base)
                                          definitions state))
                                       body-nodes))
                return-value (rebase-expression (:value return-node)
                                                renames substitutions base)
                result (inline-value return-value definitions state)
                _ (swap! state update :statements + (count rewritten))
                _ (when (> (:statements @state) inlining-statement-limit)
                    (lowering/fail "DSP inlining exceeded the code-size budget"
                                   {:limit inlining-statement-limit
                                    :function-id (:function-id expr)}))]
            {:statements (into arg-statements (into rewritten (:statements result)))
             :value (:value result)}))))))

(defn- inline-statement
  "Inline a statement, returning the hoisted statement vector that replaces it."
  [statement definitions state]
  (let [expr #(inline-value % definitions state)]
    (case (:op statement)
      :block [(assoc statement
                     :statements (vec (mapcat #(inline-statement % definitions state)
                                              (:statements statement))))]
      :declare (if-let [init (:init statement)]
                 (let [value (expr init)]
                   (if (= :record (:op (:value value)))
                     ;; A multi-output result: one local per leaf, plus a mapping
                     ;; from the bound name to those locals for projections.
                     (let [record (:value value)
                           base-name (:name statement)
                           locals (mapv (fn [leaf]
                                          {:path (:path leaf)
                                           :name (symbol (str base-name "__"
                                                              (lowering/path-label
                                                               (:path leaf))))
                                           :type (:type leaf)})
                                        (:record-leaves record))]
                       (swap! state assoc-in [:records base-name]
                              (into {} (map (fn [l] [(:path l) (:name l)])) locals))
                       (into (vec (:statements value))
                             (mapv (fn [local leaf-value]
                                     {:op :declare :name (:name local)
                                      :type (:type local) :init leaf-value})
                                   locals (:values record))))
                     (conj (:statements value) (assoc statement :init (:value value)))))
                 [statement])
      :assign (let [value (expr (:value statement))]
                (conj (:statements value) (assoc statement :value (:value value))))
      ;; A `:void` call inlines to statements and *no* value; appending the
      ;; original statement would emit a call the expansion replaced.
      :expression (let [value (expr (:value statement))]
                    (if (nil? (:value value))
                      (vec (:statements value))
                      (conj (:statements value) (assoc statement :value (:value value)))))
      :return (let [value (expr (:value statement))]
                (conj (:statements value) (assoc statement :value (:value value))))
      :buffer-store (let [value (expr (:value statement))]
                      (conj (:statements value) (assoc statement :value (:value value))))
      :data-store (let [index (expr (:index statement))
                        value (expr (:value statement))]
                    (conj (into (:statements index) (:statements value))
                          (assoc statement :index (:value index)
                                 :value (:value value))))
      (:state-store :array-store)
      (let [index (when-let [element-index (:element-index statement)]
                    (expr element-index))
            value (expr (:value statement))]
        (conj (into (if index (:statements index) [])
                    (:statements value))
              (cond-> (assoc statement :value (:value value))
                index (assoc :element-index (:value index)))))
      :if (let [condition (expr (:condition statement))]
            (conj (:statements condition)
                  (assoc statement
                         :condition (:value condition)
                         :then (first (inline-statement (:then statement)
                                                        definitions state))
                         :else (when-let [else (:else statement)]
                                 (first (inline-statement else definitions state))))))
      :while (let [condition (expr (:condition statement))]
               (conj (:statements condition)
                     (assoc statement
                            :condition (:value condition)
                            :body (first (inline-statement (:body statement)
                                                           definitions state)))))
      [statement])))

(defn- declared-locals
  "Every local a statement tree declares, in walk order. Inlining introduces
  locals the enclosing descriptor never saw, so the arena's local layout is
  rebuilt from the expanded body."
  [statement]
  (case (:op statement)
    :block (mapcat declared-locals (:statements statement))
    :declare [{:name (:name statement) :type (:type statement)}]
    :if (concat (declared-locals (:then statement))
                (when (:else statement) (declared-locals (:else statement))))
    :while (declared-locals (:body statement))
    nil))

(defn- inline-definition
  "Inline the requested callees inside a definition that stays a function.

  A definition the entry keeps is still emitted, and it may itself call one that
  was inlined, so its body gets the same treatment (D47). Record bindings are
  per body: a local name never crosses between definitions."
  [definition definitions state]
  (swap! state assoc :records {})
  (let [body (first (inline-statement (:body definition) definitions state))]
    (assoc definition
           :body body
           :locals (vec (distinct (declared-locals body)))
           :effects (lowering/collect-effects body))))

(defn- uncallable-definition?
  "Whether the calling convention cannot take this definition (D47).

  A **record return** is callable once the artifact has a state arena: the callee
  writes its lanes into the out-slots of its call partition (R7c), so
  `lower-process` gives such a definition `:out-slots`. A definition lowered for
  a *function* artifact — no arena — has none, and a record-returning definition
  with **scratch arrays** has none either, so both stay inlined. A definition with
  scratch arrays is uncallable whatever it returns: `lower-process` seeds the
  entry's scratch offsets after the whole state region, but the function path
  never resets them, so a callee's arrays would start at 0 and overlap its own
  state — and a call partition covers state only."
  [definition]
  (or (and (= :record (:return-type definition))
           (empty? (:out-slots definition)))
      (boolean (seq (:scratch definition)))))

(defn uncallable-definition-ids
  "The definitions a backend that emits calls must still inline (D47).

  `dsp/compile` adds these to whatever the definitions asked for, so the set a
  target copies is `requested ∪ uncallable`."
  [ir]
  (into #{}
        (keep (fn [[id definition]]
                (when (uncallable-definition? definition) id)))
        (:definitions ir)))

(defn inline-calls
  "Inline the linked callees named in `inline-ids` for the source-emitting
  backends.

  Pure callees are substituted. A stateful module is expanded with its locals
  renamed and its state rebased into the call site's partition (D19), so the
  JVM, JavaScript, and Wasm backends share one composition implementation.

  A definition outside `inline-ids` keeps being called and stays in
  `:definitions`, so a target that can call does not copy a definition it was
  not asked to copy (D47). Its body is still scanned, because it may call a
  definition that *is* inlined. With one argument every definition is inlined,
  which is what a target that cannot call needs."
  ([ir] (inline-calls ir (set (keys (:definitions ir)))))
  ([ir inline-ids]
   (let [definitions (:definitions ir)
         body-key (if (= :process (:op ir)) :frame-body :body)
         ;; The entry is compiled on its own, so it is never also a callee. A
         ;; process IR already excludes it; a function IR does not.
         entry-id (:entry-id ir)
         inline-ids (set inline-ids)
         state (atom {:names 0 :statements 0 :records {}
                      :inline-ids inline-ids})
         body (first (inline-statement (get ir body-key) definitions state))
         retained (reduce-kv (fn [kept id definition]
                               (if (or (contains? inline-ids id)
                                       (= id entry-id))
                                 kept
                                 (assoc kept id (inline-definition definition
                                                                   definitions
                                                                   state))))
                             (array-map)
                             definitions)
         ir (assoc ir body-key body
                   :definitions retained
                   :locals (vec (distinct (declared-locals body))))]
     (assoc ir :effects (lowering/collect-effects body)))))

(defn- requested-inline-ids
  "The definitions that asked to be copied into their call sites (D47).

  A definition whose record/tuple return is written into out-slots cannot be
  copied into a caller — it has no return value to substitute (R7c) — so a
  request to inline it is ignored."
  [lowered]
  (into #{}
        (keep (fn [[id definition]]
                ;; A process-scoped callee (Ext 3) addresses the entry's state at
                ;; absolute indices; inlining it would rebase them by D19. A
                ;; record-parameter specialization (`§3.2`) also addresses the
                ;; entry's state at base zero, but its call's `:state-base` *is*
                ;; zero, so `inline-call` rebases by nothing and a `^:inline` one
                ;; copies in directly with its hidden element indices
                ;; substituted.
                (when (and (:inline definition)
                           (not (:process-scoped definition))
                           (empty? (:out-slots definition)))
                  id)))
        (:definitions lowered)))

(defn prepare-for-target
  "Prepare lowered IR for an entry, compiling the calls a target needs (D47).

  `calls?` is the target's capability as data (`targets.capability/calls?`),
  passed in so this front-end namespace never depends on `targets/*`. A process
  on a target that emits a call keeps its call sites, copying only the
  definitions it must: the ones that asked (`^:inline`) plus the ones no method
  can take. A target that evaluates the call graph rather than emitting from it —
  the interpreter — is handed the IR as it is: nothing is inlined for a backend
  that emits no call at all.

  A **function** entry is inlined even on a calling target: its class has no state
  arrays — a function is a pure scalar expression — so there is no arena for a
  callee's partition to live in. D19's partitions exist on the process path.

  This is the last thing the compiler does before a target sees the IR, and it is
  the *compiler's* step rather than the JVM entry point's: a backend emits from
  prepared IR whatever world it is running in."
  [calls? entry lowered]
  (if-not calls?
    lowered
    (if (= :process entry)
      (inline-calls lowered
                    (into (uncallable-definition-ids lowered)
                          (requested-inline-ids lowered)))
      (inline-calls lowered))))
