#lang racket/base
(require "../common/phase.rkt"
         "../common/phase+space.rkt"
         "../common/small-hash.rkt"
         "../common/performance.rkt"
         "../syntax/bulk-binding.rkt"
         "../syntax/module-binding.rkt"
         "../common/module-path.rkt"
         (only-in (submod "../common/module-path.rkt" for-intern)
                  set-module-path-index-resolved!)
         "../compile/module-use.rkt"
         "../expand/root-expand-context.rkt"
         "../expand/portal-syntax.rkt"
         "../host/linklet.rkt"
         "namespace.rkt"
         "provided.rkt"
         "registry.rkt"
         (submod "namespace.rkt" for-module)
         (only-in '#%unsafe
                  unsafe-start-atomic
                  unsafe-end-atomic))

(provide make-module-namespace
         raise-unknown-module-error

         namespace->module-instance
         namespace->module-namespace
         namespace-copy-shifted-requires!
         namespace-install-module-namespace!
         namespace-record-module-instance-attached!
         module-force-bulk-binding!
         module-instantiates-at-level?
         
         build-module-instance-shifted-requires
         namespace-save-shifted-requires!
         
         namespace->module-linklet-info
         (struct-out module-linklet-info)
         
         make-module
         declare-module!
         module-self
         module-requires
         module-recur-requires
         module-flattened-requires
         module-provides
         module-primitive?
         module-is-predefined?
         module-cross-phase-persistent?
         module-no-protected?
         module-inspector
         module-submodule-names
         module-supermodule-name
         module-get-all-variables
         module-access
         module-compute-access!
         module-realm
         
         module-instance-namespace
         module-instance-module
         module-instance-shifted-requires
         module-instance-attach-dependencies
         set-module-instance-attach-dependencies!

         cross-phase-module-instance-run-all-levels!

         namespace-module-instantiate!
         namespace-module-visit!
         namespace-module-make-available!
         namespace-primitive-module-visit!
         namespace-visit-available-modules!
         namespace-run-available-modules!

         namespace-module-get-portal-syntax-lookup

         namespace-module-use->module+linklet-instances)

(module+ for-module-reflect
  (provide (struct-out module)))

;; ----------------------------------------

(struct module (source-name     ; #f, symbol, or complete path
                self            ; module path index used for a self reference
                requires        ; list of (cons phase list-of-module-path-index)
                recur-requires  ; list of (list boolean ...) in parallel to `requires`
                flattened-requires ; #f or list of (vector mpi (list phase ...)), which is flattened version of `requires`
                provides        ; phase-level -> sym -> binding or (provided binding bool bool); see [*] below
                [access #:mutable] ; phase-level -> sym -> 'provided or 'protected; computed on demand from `provides`
                language-info   ; #f or vector
                realm           ; symbol
                min-phase-level ; phase-level
                max-phase-level ; phase-level
                phase-level-linklet-info-callback ; phase-level namespace -> module-linklet-info-or-#f
                force-bulk-binding ; bulk-binding-registry -> any
                prepare-instance  ; box namespace phase-shift bulk-binding-registry inspector -> any
                instantiate-phase ; box namespace phase-shift phase-level bulk-binding-registry inspector -> any
                primitive?      ; inline variable values in compiled code?
                is-predefined?  ; always defined on startup?
                cross-phase-persistent?
                no-protected?   ; short cut for checking protected access
                inspector       ; declaration-time inspector
                submodule-names ; associated submodules (i.e, when declared together)
                supermodule-name ; associated supermodule (i.e, when declared together)
                get-all-variables ; for `module->indirect-exports`
                get-portal-syntax-callback) ; for `identifier-binding-portal-syntax`
  #:authentic)

;; [*] Beware that tables in `provides` may map non-interned symbols
;;     to provided bindings, in case something like a lifted
;;     identifier was provided. Since lifting generates a locally
;;     deterministic unreadable symbol that is intended to be specific
;;     to a particular module, `require`ing unreadable symbols can
;;     create collisions. Still, the provided binding is supposed to
;;     be accessible via `dynamic-require`.

(struct module-linklet-info (linklet-or-instance ; #f, linklet, or instance supplied for cross-linking optimization
                             module-uses         ; #f or vector for linklet's imports
                             self                ; self modidx
                             inspector           ; declaration-time inspector
                             extra-inspector     ; optional extra inspector
                             extra-inspectorsss) ; optional extra inspector sets per variable per import
  #:authentic
  #:transparent)

(define (make-module #:source-name [source-name #f]
                     #:self self
                     #:requires [requires null]
                     #:recur-requires [recur-requires (for/list ([phase+mps (in-list requires)])
                                                        (for/list ([mp (in-list (cdr phase+mps))])
                                                          #t))]
                     #:flattened-requires [flattened-requires #f]
                     #:provides provides
                     #:min-phase-level [min-phase-level 0]
                     #:max-phase-level [max-phase-level 0]
                     #:instantiate-phase-callback instantiate-phase
                     #:force-bulk-binding-callback [force-bulk-binding void]
                     #:prepare-instance-callback [prepare-instance void]
                     #:phase-level-linklet-info-callback [phase-level-linklet-info-callback
                                                          (lambda (phase-level ns insp) #f)]
                     #:language-info [language-info #f]
                     #:realm [realm 'racket]
                     #:primitive? [primitive? #f]
                     #:predefined? [predefined? #f]
                     #:cross-phase-persistent? [cross-phase-persistent? primitive?]
                     #:no-protected? [no-protected? #f]
                     #:submodule-names [submodule-names null]
                     #:supermodule-name [supermodule-name #f]
                     #:get-all-variables [get-all-variables (lambda () null)] ; ok to omit exported
                     #:get-portal-syntax-callback [get-portal-syntax-callback (lambda (data-box phase sym) #f)])
  (module source-name
          self
          requires
          recur-requires
          flattened-requires
          provides
          #f ; access
          language-info
          realm
          min-phase-level max-phase-level
          phase-level-linklet-info-callback
          force-bulk-binding
          prepare-instance
          instantiate-phase
          primitive?
          predefined?
          cross-phase-persistent?
          no-protected?
          (current-code-inspector)
          submodule-names
          supermodule-name
          get-all-variables
          get-portal-syntax-callback))

;; A `module-instance` represents the instantiation of a module in a particular
;; namespace. If a module instance is attached from one namespace to another,
;; it's really the `namespace` within the instance that is shared, not the
;; `module-instance` object.
(struct module-instance (namespace
                         module                        ; can be #f for the module being expanded
                         [shifted-requires #:mutable]  ; computed on demand; shifted from `module-requires` or `module-flattened-requires`
                         phase-level-to-state          ; phase-level -> #f, 'available, or 'started
                         [made-available? #:mutable]   ; no #f in `phase-level-to-state`?
                         [attached? #:mutable]         ; whether the instance has been attached elsewhere
                         data-box                      ; for use by module implementation
                         portal-syntaxes               ; for a module being expanded 
                         ;; For cross-phase persistent modules:
                         [all-levels-started? #:mutable] ; all phase levels are run?
                         [attach-dependencies #:mutable]) ; list of mpi; see `variable-reference-add-attach-dependency!`
  #:authentic)

(define (make-module-instance m-ns m portal-syntaxes)
  (module-instance m-ns           ; namespace
                   m              ; module
                   #f             ; shifted-requires (not yet computed)
                   (make-small-hasheqv) ; phase-level-to-state
                   #f             ; made-available?
                   #f             ; attached?
                   (box #f)       ; data-box
                   portal-syntaxes
                   #f             ; all-levels-started?
                   null))         ; attach-dependencies

;; ----------------------------------------

;; Create a namespace for expanding a module
(define (make-module-namespace ns
                               #:mpi name-mpi
                               #:root-expand-context root-expand-ctx
                               #:for-submodule? for-submodule?
                               #:portal-syntaxes portal-syntaxes)
  (define phase 0) ; always start at 0 when compiling a module
  (define name (module-path-index-resolve name-mpi))
  (define m-ns
    ;; Keeps all module declarations, but makes a fresh space of instances
    (struct-copy namespace (new-namespace ns
                                          #:root-expand-ctx root-expand-ctx
                                          #:register? #f)
                 [mpi name-mpi]
                 [source-name (resolved-module-path-root-name name)]
                 [phase phase]
                 [0-phase phase]
                 [submodule-declarations (if for-submodule?
                                             ;; Same set of submodules:
                                             (namespace-submodule-declarations ns)
                                             ;; Fresh set of submodules:
                                             (make-small-hasheq))]
                 [available-module-instances (make-hasheqv)]
                 [available-cross-phase-module-instances (box null)]
                 [module-instances (make-hasheqv)]
                 [declaration-inspector (current-code-inspector)]))
  (small-hash-set! (namespace-phase-to-namespace m-ns) phase m-ns)
  (define at-phase (make-hasheq))
  (hash-set! (namespace-module-instances m-ns) phase at-phase)
  (hash-set! at-phase name (make-module-instance m-ns #f portal-syntaxes))
  m-ns)

;; ----------------------------------------

(define (declare-module! ns m mod-name #:with-submodules? [with-submodules? #t])
  (define prior-m (and with-submodules?
                       (hash-ref (module-registry-declarations (namespace-module-registry ns))
                                 mod-name
                                 #f)))
  (define prior-mi (and prior-m
                        (not (eq? m prior-m))
                        (namespace->module-instance ns mod-name (namespace-phase ns))))
  (when (and prior-m (not (eq? m prior-m)))
    (check-redeclaration-ok prior-m prior-mi mod-name))
  (if with-submodules?
      (hash-set! (module-registry-declarations (namespace-module-registry ns)) mod-name m)
      (small-hash-set! (namespace-submodule-declarations ns) mod-name m))
  (when with-submodules?
    ;; Register this module's exports for use in resolving bulk
    ;; bindings, so that bulk bindings can be shared among other
    ;; modules when unmarshaling; we don't do this without
    ;; `with-submodules?` to avoid leaking submodules being
    ;; expanded, but see also `bind-all-provides!`
    (register-bulk-provide! (namespace-bulk-binding-registry ns)
                            mod-name
                            (module-self m)
                            (module-provides m))
    ;; Tell resolver that the module is declared
    ((current-module-name-resolver) mod-name #f))
  ;; If this module is already instantiated, re-instantiate it
  (when prior-mi
    (define m-ns (module-instance-namespace prior-mi))
    (define states (module-instance-phase-level-to-state prior-mi))
    (define phase (namespace-phase ns))
    (define visit? (eq? 'started (small-hash-ref states (add1 phase) #f)))
    (define run? (eq? 'started (small-hash-ref states phase #f)))

    (define at-phase (hash-ref (namespace-module-instances ns) phase))
    (hash-set! at-phase mod-name (make-module-instance m-ns m #f))

    (set-module-instance-shifted-requires! prior-mi #f)
    (namespace-clear-shifted-requires! ns mod-name)

    (when visit?
      (namespace-module-visit! ns (namespace-mpi m-ns) phase))
    (when run?
      (namespace-module-instantiate! ns (namespace-mpi m-ns) phase))))

(define (check-redeclaration-ok prior-m prior-mi mod-name)
  (when (module-cross-phase-persistent? prior-m)
    (raise-arguments-error 'module
                           "cannot redeclare cross-phase persistent module"
                           "module name" (module-name->error-string mod-name)))
  (when (and prior-mi
             (or (module-instance-attached? prior-mi)
                 (not (inspector-superior? (current-code-inspector)
                                           (namespace-inspector (module-instance-namespace prior-mi))))))
    (raise-arguments-error 'module
                           "current code inspector cannot redeclare module"
                           "module name" (module-name->error-string mod-name))))

(define (raise-unknown-module-error who mod-name)
  (raise-arguments-error who
                         "unknown module" 
                         "module name" (module-name->error-string mod-name)))

(define (namespace->module-linklet-info ns name phase-level)
  (define m (namespace->module ns name))
  (and m
       ((module-phase-level-linklet-info-callback m) phase-level ns (module-inspector m))))

(define (module-name->error-string mod-name)
  (unquoted-printing-string (format "~a" mod-name)))

;; ----------------------------------------

(define (namespace->module-instance ns name 0-phase
                                    #:complain-on-failure? [complain-on-failure? #f]
                                    #:check-available-at-phase-level [check-available-at-phase-level #f]
                                    #:unavailable-callback [unavailable-callback void])
  (define mi
    (or (hash-ref (hash-ref (namespace-module-instances ns) 0-phase #hasheq())
                  name
                  #f)
        ;; A cross-phase persistent instance, which is shared by all
        ;; namespaces that share the module registry:
        (hash-ref (module-registry-cross-phase-instances (namespace-module-registry ns)) name #f)
        ;; A cross-phase persistent instance for a submodule of a module
        ;; being expanded, which is local to a namespace:
        (hash-ref (namespace-module-instances ns) name #f)
        (and complain-on-failure?
             (error 'require
                    (string-append
                     "namespace mismatch;\n"
                     " reference to a module that is not instantiated\n"
                     "  module: ~a\n"
                     "  phase: ~a")
                    name
                    0-phase))))
  (if (and mi check-available-at-phase-level)
      (check-availablilty mi check-available-at-phase-level unavailable-callback)
      mi))

(define (namespace-install-module-namespace! ns name 0-phase m existing-m-ns run-phase)
  (cond
    [(module-cross-phase-persistent? m)
     ;; A cross-phase persistent module has a single instance per
     ;; registry, so share that instance with the destination registry;
     ;; the caller has made sure that all phase levels have been run
     (define existing-mi (namespace->module-instance existing-m-ns name 0))
     (unless existing-mi
       (error 'namespace-attach-module "internal error: cannot find cross-phase persistent instance: ~s" name))
     (set-module-instance-attached?! existing-mi #t)
     (hash-set! (module-registry-cross-phase-instances (namespace-module-registry ns)) name existing-mi)]
    [else
     (define m-ns (struct-copy namespace ns
                               [mpi (namespace-mpi existing-m-ns)]
                               [source-name (namespace-source-name existing-m-ns)]
                               [root-expand-ctx (box (unbox (namespace-root-expand-ctx existing-m-ns)))]
                               [phase (namespace-phase existing-m-ns)]
                               [0-phase (namespace-0-phase existing-m-ns)]
                               [phase-to-namespace (make-small-hasheqv)]
                               [phase-level-to-definitions (make-small-hasheqv)]
                               [declaration-inspector (module-inspector m)]
                               [inspector (namespace-inspector existing-m-ns)]))
     (define mi (make-module-instance m-ns m #f))
     (set-module-instance-attached?! mi #t)
     (define run-phase-level (phase- run-phase 0-phase))
     (small-hash-set! (namespace-phase-to-namespace m-ns) 0-phase m-ns)
     (small-hash-set! (namespace-phase-level-to-definitions m-ns)
                      run-phase-level
                      (namespace->definitions existing-m-ns run-phase-level))
     (small-hash-set! (module-instance-phase-level-to-state mi) run-phase-level 'started)
     (define at-phase (or (hash-ref (namespace-module-instances ns) 0-phase #f)
                          (let ([at-phase (make-hasheq)])
                            (hash-set! (namespace-module-instances ns) 0-phase at-phase)
                            at-phase)))
     (hash-set! at-phase name mi)]))

(define (namespace-create-module-instance! ns name 0-phase m mpi)
  (define m-ns (struct-copy namespace ns
                            [mpi mpi]
                            [source-name (or (module-source-name m)
                                             (resolved-module-path-root-name
                                              (module-path-index-resolve mpi)))]
                            [root-expand-ctx (box #f)] ; maybe set to non-#f by running
                            [phase 0-phase]
                            [0-phase 0-phase]
                            [phase-to-namespace (make-small-hasheqv)]
                            [phase-level-to-definitions (make-small-hasheqv)]
                            [declaration-inspector (module-inspector m)]
                            [inspector (make-inspector (module-inspector m))]))
  (small-hash-set! (namespace-phase-to-namespace m-ns) 0-phase m-ns)
  (define mi (make-module-instance m-ns m #f))
  (if (module-cross-phase-persistent? m)
      (if (expansion-time-module-name? name)
          ;; A submodule of a module being expanded: the instance is
          ;; local to that expansion's namespace, since syntax literals
          ;; refer to the requesting module path index
          (hash-set! (namespace-module-instances ns) name mi)
          (hash-set! (module-registry-cross-phase-instances (namespace-module-registry ns)) name mi))
      (let ([at-phase (or (hash-ref (namespace-module-instances ns) 0-phase #f)
                          (let ([at-phase (make-hasheq)])
                            (hash-set! (namespace-module-instances ns) 0-phase at-phase)
                            at-phase))])
        (hash-set! at-phase name mi)))
  mi)

(define (check-availablilty mi check-available-at-phase-level unavailable-callback)
  (define m (module-instance-module mi))
  (cond
    [(and m
          (<= (module-min-phase-level m) (add1 check-available-at-phase-level) (module-max-phase-level m)))
     (define state (small-hash-ref (module-instance-phase-level-to-state mi) (add1 check-available-at-phase-level) #f))
     (cond
       [(not state) (unavailable-callback mi)]
       [(and (eq? state 'available)
             (module-cross-phase-persistent? m))
        ;; The instance may have been made available in a different namespace
        ;; than the one where it's being used, so make sure it's run
        (cross-phase-module-instance-run-all-levels! mi)
        mi]
       [else mi])]
    [else mi]))

(define (namespace->module-namespace ns name 0-phase
                                     #:complain-on-failure? [complain-on-failure? #f]
                                     #:check-available-at-phase-level [check-available-at-phase-level #f]
                                     #:unavailable-callback [unavailable-callback void])
  (define mi (namespace->module-instance ns name 0-phase
                                         #:complain-on-failure? complain-on-failure?
                                         #:check-available-at-phase-level check-available-at-phase-level
                                         #:unavailable-callback unavailable-callback))
  (and mi (module-instance-namespace mi)))

(define (namespace-record-module-instance-attached! ns mod-name phase)
  (define mi (namespace->module-instance ns mod-name phase))
  (set-module-instance-attached?! mi #t))

;; Before attaching amodule declaration to a new namespace, make sure
;; that its syntax deserialization is associated with the original
;; bulk-binding regsitry
(define (module-force-bulk-binding! m ns)
  ((module-force-bulk-binding m) (namespace-bulk-binding-registry ns)))

(define (module-instantiates-at-level? m phase-level)
  (and (not (label-phase? phase-level))
       (<= (module-min-phase-level m) phase-level (module-max-phase-level m))))

;; ----------------------------------------

;; Create a module instance as needed, and then run the specified phase;
;; see also `run-module-instance!`, below
(define (namespace-module-instantiate! ns mpi instance-phase #:run-phase [run-phase (namespace-phase ns)]
                                       #:skip-run? [skip-run? #f]
                                       #:otherwise-available? [otherwise-available? #t]
                                       #:seen [seen #hasheq()]
                                       #:seen-list [seen-list null]
                                       #:recur? [recur? #t]
                                       #:minimum-inspector [minimum-inspector #f]
                                       #:transitive-record [transitive-modules #f]
                                       #:cross-phase-all-levels? [cross-phase-all-levels? #f])
  (unless (module-path-index? mpi)
    (error "not a module path index:" mpi))
  (define name (module-path-index-resolve mpi #t))
  (when (and transitive-modules (pair? seen-list))
    (hash-set! transitive-modules name (hash-set (hash-ref transitive-modules name #hasheqv()) instance-phase #t)))
  (define m (namespace->module ns name))
  (unless m (raise-unknown-module-error 'instantiate name))
  (define (instantiate! instance-phase run-phase ns
                        #:mpi [mpi mpi]
                        #:run-ns [run-ns ns]
                        #:skip-run? [skip-run? skip-run?]
                        #:transitive-record [transitive-modules transitive-modules]
                        #:all-levels? [all-levels? #f])
    ;; Get or create a namespace for the module+phase combination:
    (define mi (or (namespace->module-instance ns name instance-phase)
                   (namespace-create-module-instance! ns name instance-phase m mpi)))
    (run-module-instance! mi run-ns #:run-phase run-phase
                          #:skip-run? skip-run?
                          #:otherwise-available? otherwise-available?
                          #:seen seen
                          #:seen-list seen-list
                          #:recur? recur?
                          #:minimum-inspector minimum-inspector
                          #:transitive-record transitive-modules
                          #:all-levels? all-levels?)
    mi)
  (cond
   [(module-cross-phase-persistent? m)
    ;; A cross-phase persistent module is instantiated with phase
    ;; shift 0 and shared with all phases. Its phase level 0 is run
    ;; eagerly (unless `skip-run?`), while all other phase levels are
    ;; run together on demand: when a phase level other than 0 is
    ;; requested, when the instance is visited as available, or when
    ;; it's attached to a different namespace
    (define run-phase-level (and instance-phase (phase- run-phase instance-phase)))
    ;; When the request is for a negative phase level (e.g., a
    ;; `for-syntax` import of a module that is run at phase 0) or for
    ;; the label phase, then no phase level of the module would run
    ;; for a non-cross-phase persistent module; so, don't run phase
    ;; level 0 yet, but make the module available --- unless all phase
    ;; levels of a cross-phase persistent module are being run, since
    ;; those levels can refer to this module's phase-level-0 variables
    (define defer? (and (not cross-phase-all-levels?)
                        (or (not run-phase-level)
                            (negative? run-phase-level))))
;; Record the modules that this one requires as transitively instantiated
    ;; (for pruning redundant instantiations in a module being compiled) only
    ;; when the module is reached at phase 0; at another phase, a run-time
    ;; request can be deferred, so it doesn't imply that the required
    ;; modules are instantiated at phase 0
    (define transitive-record (and (eqv? instance-phase 0) transitive-modules))
    (define all-levels? (and (not skip-run?)
                             (not defer?)
                             (or cross-phase-all-levels?
                                 (and run-phase-level
                                      (<= 1 run-phase-level (module-max-phase-level m))))))
    (define mi
      (cond
        [(or (expansion-time-module-name? name)
             (not (hash-ref (module-registry-declarations (namespace-module-registry ns)) name #f)))
         ;; A submodule of a module being expanded, which is declared
         ;; only in `ns`; the instance is local to the expansion, so
         ;; `mpi` (likely relative to the enclosing module) is right
         (instantiate! 0 0 ns
                       #:skip-run? (or skip-run? defer?)
                       #:transitive-record transitive-record
                       #:all-levels? all-levels?)]
        [else
         ;; The instance is shared by all namespaces that use the registry,
         ;; but run it with the requesting namespace, so that other modules
         ;; are made available there
         (instantiate! 0 0 (or (namespace-root-namespace ns) ns)
                       ;; The instance is shared, so it should not refer to `mpi` if
                       ;; that's relative to some module that is being expanded; that
                       ;; matters for a cross-phase persistent module with syntax literals
                       #:mpi (module-path-index->self-free mpi name)
                       #:run-ns ns
                       #:skip-run? (or skip-run? defer?)
                       #:transitive-record transitive-record
                       #:all-levels? all-levels?)]))
    ;; Make phase levels other than 0 available in the requesting
    ;; namespace; that's needed even if the instance has been made
    ;; available in other namespaces already
    (when (and otherwise-available?
               instance-phase
               (not (module-instance-all-levels-started? mi))
               (or defer?
                   ((module-max-phase-level m) . > . 0)))
      (define bx (namespace-available-cross-phase-module-instances ns))
      (unless (memq mi (unbox bx))
        (set-box! bx (cons mi (unbox bx)))))]
   [else
    (void (instantiate! instance-phase run-phase ns))]))

;; Runs all phase levels of a cross-phase persistent module instance,
;; if they haven't been run already
(define (cross-phase-module-instance-run-all-levels! mi [ns (module-instance-namespace mi)])
  (unless (module-instance-all-levels-started? mi)
    (registry-call-with-lock
     (namespace-module-registry ns)
     (lambda ()
       ;; Running a phase level for the first time can resolve (and load)
       ;; module paths, which must happen in the instance's registry, not
       ;; whatever namespace is current (such as an attach destination)
       (parameterize ([current-namespace ns])
         (run-module-instance! mi ns #:run-phase 0 #:skip-run? #f #:otherwise-available? #f
                               #:all-levels? #t))))))

;; A module being expanded has a name with an uninterned symbol at its root
(define (expansion-time-module-name? name)
  (define r (resolved-module-path-root-name name))
  (and (symbol? r) (not (symbol-interned? r))))

;; Returns a module path index that resolves the same as `mpi` but
;; does not depend on any module being expanded. A module path index
;; that is relative to a "self" module path index (which has no path)
;; is specific to an expansion or instantiation, so it's replaced. The
;; replacement is made from the resolved name, and it's given that
;; resolution directly, instead of resolving it again: a module name
;; resolver (such as the one in an embedding executable) can map a
;; module path differently depending on what it's relative to, so a
;; differently anchored module path index might resolve differently. A
;; filesystem path in the replacement is re-anchored when it is
;; serialized into a module that refers to the instance.
(define (module-path-index->self-free mpi name)
  (cond
    [(let loop ([mpi mpi])
       (define-values (path base) (module-path-index-split mpi))
       (cond
         [(not path) #f] ; a "self" module path index
         [(module-path-index? base) (loop base)]
         [else #t]))
     mpi]
    [else
     (define new-mpi (module-path-index-join (resolved-module-path->module-path name) #f))
     (set-module-path-index-resolved! new-mpi name)
     new-mpi]))

(define (namespace-module-visit! ns mpi instance-phase #:visit-phase [visit-phase (namespace-phase ns)]
                                 #:transitive-record [transitive-modules #f])
  (namespace-module-instantiate! ns mpi instance-phase #:run-phase (add1 visit-phase)
                                 #:transitive-record transitive-modules))

(define (namespace-module-make-available! ns mpi instance-phase #:visit-phase [visit-phase (namespace-phase ns)]
                                          #:transitive-record [transitive-modules #f])
  (namespace-module-instantiate! ns mpi instance-phase #:run-phase (add1 visit-phase) #:skip-run? #t
                                 #:transitive-record transitive-modules))

(define (namespace-module-get-portal-syntax-lookup ns mpi phase-shift)
  (define name (module-path-index-resolve mpi #t))
  ;; Get or create a namespace for the module+phase combination:
  (define ready-mi (namespace->module-instance ns name phase-shift))
  (define (try-namespace-lookup ns phase sym)
    (define v (namespace-get-transformer ns phase sym (lambda () #f)))
    (and (portal-syntax? v)
         (portal-syntax-content v)))
  (cond
    [(and ready-mi (module-instance-portal-syntaxes ready-mi))
     => (lambda (portal-syntaxes)
          (lambda (phase sym)
            (hash-ref (hash-ref portal-syntaxes phase #hasheqv()) sym #f)))]
    [(top-level-module-path-index? mpi)
     (lambda (phase sym)
       (try-namespace-lookup ns (phase+ phase phase-shift) sym))]
    [(non-self-module-path-index? mpi)
     (define mi (or ready-mi
                    (let ([m (namespace->module ns name)])
                      (unless m (raise-unknown-module-error 'identifier-binding-portal-syntax name))
                      (namespace-create-module-instance! ns name phase-shift m mpi))))
     (define m-ns (module-instance-namespace mi))
     (define bulk-binding-registry (namespace-bulk-binding-registry m-ns))
     (define m (module-instance-module mi))
     (define insp (module-inspector m))
     (define data-box (module-instance-data-box mi))
     (define prep (module-prepare-instance m))
     (prep data-box m-ns phase-shift mpi bulk-binding-registry insp)
     (define get (module-get-portal-syntax-callback m))
     (lambda (phase sym)
       (or (get data-box phase sym)
           ;; in case a top-level definition happened in the module's namespace:
           (try-namespace-lookup m-ns phase sym)))]
    [else
     ;; self MPI can only refer to a for-label portal binding
     (lambda (phase sym)
       (try-namespace-lookup ns phase sym))]))

;; The `instance-phase` corresponds to the phase shift for the module
;; instances. The module may have content at different phase levels,
;; which are all consistently shifted. The `run-phase` is an absolute
;; phase that should be immediately run, unless `skip-run?` is true;
;; to put it another way, phase level `(phase- instance-phase
;; run-phase)` within the instance should be run immediately.
;; Normally, the instance is made available at all other non-negative
;; phases, but `#:otherwise-available?` controls that behavior.
(define (run-module-instance! mi ns #:run-phase run-phase
                              #:skip-run? skip-run? 
                              #:otherwise-available? otherwise-available?
                              #:recur? [recur? #t]
                              #:seen [seen #hasheq()]
                              #:seen-list [seen-list null]
                              #:minimum-inspector [minimum-inspector #f]
                              #:transitive-record [transitive-modules #f]
                              #:all-levels? [all-levels? #f]) ; for a cross-phase persistent module
  (performance-region
   ['eval 'requires]
   ;; Nothing to do if we've run this phase already and made the
   ;; instance sufficiently available:
   (define m-ns (module-instance-namespace mi))
   (define instance-phase (namespace-0-phase m-ns))
   (define run-phase-level (phase- run-phase instance-phase))
   (define m (module-instance-module mi))
   (define inspector (and m (module-inspector m)))
   (when (and minimum-inspector inspector)
     (unless (or (eq? inspector minimum-inspector)
                 (inspector-superior? inspector minimum-inspector))
       (error 'require
              "cannot import module with weaker code inspector\n  module: ~a"
              (module-path-index-resolve
               (namespace-mpi (module-instance-namespace mi))))))
   (unless (and (or skip-run?
                    (eq? 'started (small-hash-ref (module-instance-phase-level-to-state mi) run-phase-level #f)))
                (or (not all-levels?)
                    (module-instance-all-levels-started? mi))
                (or (not otherwise-available?)
                    (module-instance-made-available? mi))
                (or (not transitive-modules)
                    ;; need to traverse cross-phase to get all transitive modules
                    ;; registered, even though we won't have to do more than that
                    ;; (`m` is #f for a module that's being expanded, which
                    ;; is reported as an error below)
                    (not (and m (module-cross-phase-persistent? m)))
                    ;; ... but a cross-phase persistent instance is always traversed
                    ;; at phase 0, so once per `transitive-modules` table is enough;
                    ;; the table's consumer looks up only resolved module paths, so
                    ;; it's ok to use `mi` as a marker key
                    (hash-ref transitive-modules mi #f)))
     ;; Something to do...
     (define m (module-instance-module mi))
     (unless m
       (error 'require "import cycle detected; trying to run module being expanded"))
     (when (and transitive-modules
                recur?
                (module-cross-phase-persistent? m))
       (hash-set! transitive-modules mi #t))
     (define mpi (namespace-mpi m-ns))
     (define phase-shift instance-phase) ; instance phase = phase shift
     (define bulk-binding-registry (namespace-bulk-binding-registry m-ns))
     
     (when recur?

       (when (hash-ref seen mi #f)
         (error 'require
                (apply string-append
                       "import cycle detected during module instantiation\n"
                       "  dependency chain:"
                       (module-instances->indented-module-names mi seen-list))))

       (define record-shifted-requires-at-name
         (cond
           [(module-instance-shifted-requires mi) #f]
           [else
            ;; We haven't shifted required mpis already
            ;; the list of required mpis is pruned to the set that we
            ;; need to explicitly instaniate, where others are presumed
            ;; to be instantiated transitively and we should skip trying
            ;; again for this module's direct require
            (define name (module-path-index-resolve mpi))
            (define shifted-requires (build-module-instance-shifted-requires ns m mpi name))
            (set-module-instance-shifted-requires! mi shifted-requires)
            (and (non-self-derived-module-path-index? mpi)
                 name)]))

       ;; Recur for required modules:
       (define new-seen (hash-set seen mi #t))
       (define (recur-instantiate! req-mpi req-phase req-recur?)
         (namespace-module-instantiate! ns req-mpi (phase+ instance-phase req-phase)
                                        #:run-phase run-phase
                                        #:skip-run? skip-run?
                                        #:otherwise-available? otherwise-available?
                                        #:seen new-seen
                                        #:seen-list (cons mi seen-list)
                                        #:recur? req-recur?
                                        #:minimum-inspector inspector
                                        #:transitive-record transitive-modules
                                        ;; Running all phase levels of a cross-phase persistent
                                        ;; module means running all of the levels of the
                                        ;; (cross-phase persistent) modules that it requires
                                        #:cross-phase-all-levels? (and all-levels?
                                                                       (not (label-phase? req-phase)))))
       (if (not (module-flattened-requires m))
           ;; traverse per-phase list of mpis
           (for ([phase+mpis (in-list (module-instance-shifted-requires mi))]
                 [recurs (in-list (module-recur-requires m))])
             (define req-phase (car phase+mpis))
             (for ([req-mpi (in-list (cdr phase+mpis))]
                   [recur (in-list recurs)]
                   #:when req-mpi)
               (recur-instantiate! req-mpi req-phase recur)))
           ;; traverse per-mpi list of phases
           (for ([mpi+phases (in-list (module-instance-shifted-requires mi))])
             (define req-mpi (vector-ref mpi+phases 0))
             (for ([req-phase (in-list (vector-ref mpi+phases 1))])
               (recur-instantiate! req-mpi req-phase #f))))

       (when record-shifted-requires-at-name
         ;; Recurring forced resolutions, so we can now save resolved paths for future use
         (namespace-save-shifted-requires! ns m
                                           record-shifted-requires-at-name
                                           (module-instance-shifted-requires mi))))

     ;; Run or make available phases of the module body; a
     ;; cross-phase persistent module is run at all of its
     ;; phase levels when `all-levels?`, since it's instantiated once
     ;; for all phases
     (define run-all-levels? (and all-levels? (module-cross-phase-persistent? m)))
     (unless (label-phase? instance-phase)
       (for ([phase-level (in-range (module-max-phase-level m) (sub1 (module-min-phase-level m)) -1)])
         (define phase (phase+ phase-level phase-shift))
         (cond
          [(and (not skip-run?)
                (or (eqv? phase run-phase)
                    run-all-levels?))
           ;; This is the phase to make sure that we've run
           (call-with-atomic-mode-for-cross-phase
            (module-cross-phase-persistent? m)
            (lambda ()
              (unless (eq? 'started (small-hash-ref (module-instance-phase-level-to-state mi) phase-level #f))
                (small-hash-set! (module-instance-phase-level-to-state mi) phase-level 'started)
                (void (namespace->definitions m-ns phase-level))
                (define p-ns (namespace->namespace-at-phase m-ns phase))
                (define insp (module-inspector m))
                (define data-box (module-instance-data-box mi))
                (define prep (module-prepare-instance m))
                (define go (module-instantiate-phase m))
                (prep data-box p-ns phase-shift mpi bulk-binding-registry insp)
                (go data-box p-ns phase-shift phase-level mpi bulk-binding-registry insp))))]
          [(and otherwise-available?
                (not (negative? run-phase))
                (not (small-hash-ref (module-instance-phase-level-to-state mi) phase-level #f)))
           ;; This is a phase to merely make available; for a cross-phase
           ;; persistent module, `namespace-module-instantiate!` registers
           ;; the instance as available in the requesting namespace
           (unless (module-cross-phase-persistent? m)
             (hash-update! (namespace-available-module-instances ns)
                           phase
                           (lambda (l) (cons mi l))
                           null))
           (small-hash-set! (module-instance-phase-level-to-state mi) phase-level 'available)])))

     (when run-all-levels?
       (set-module-instance-all-levels-started?! mi #t))

     (when otherwise-available?
       (set-module-instance-made-available?! mi #t))

     (when (label-phase? instance-phase)
       ;; no phase is run for the label phase, so we still need to make
       ;; sure bulk bindings are registered
       (module-force-bulk-binding! m ns))

     (unless skip-run?
       ;; In case there's no such phase for this module instance, claim 'started
       ;; to short-circuit future attempts:
       (small-hash-set! (module-instance-phase-level-to-state mi) run-phase-level 'started)))))

;; A phase level of a cross-phase persistent module instance is run in
;; atomic mode, so that it's run completely or not at all, even if the
;; running thread is killed or suspended (e.g., by a custodian
;; shutdown): the instance is shared, so a partially run phase level
;; would break every other user of the instance, and other threads must
;; not see the level as started while it's still running. The cost is
;; that the body of a cross-phase persistent module must not block,
;; which is part of the contract for `#:unsafe-cross-phase-persistent`
;; and is ensured by the grammar for `#:cross-phase-persistent` (except
;; for a structure-type property guard, which could do anything).
;; An exception or other escape ends atomic mode before any exception
;; handler outside of the body runs, since a handler (such as one that
;; prints an error message) might block.
(define (call-with-atomic-mode-for-cross-phase atomic? thunk)
  (cond
    [atomic?
     (with-handlers ([(lambda (x) #t) (lambda (x) (raise x))])
       (dynamic-wind
        unsafe-start-atomic
        thunk
        unsafe-end-atomic))]
    [else (thunk)]))

(define (namespace-visit-available-modules! ns [run-phase (namespace-phase ns)])
  (namespace-run-available-modules! ns (add1 run-phase)))

(define (namespace-run-available-modules! ns [run-phase (namespace-phase ns)])
  (registry-call-with-lock
   (namespace-module-registry ns)
   (lambda ()
     (let loop ()
       (define cp-mis (unbox (namespace-available-cross-phase-module-instances ns)))
       (define mis (hash-ref (namespace-available-module-instances ns) run-phase null))
       (unless (and (null? cp-mis) (null? mis))
         (set-box! (namespace-available-cross-phase-module-instances ns) null)
         (hash-set! (namespace-available-module-instances ns) run-phase null)
         (for ([mi (in-list (reverse cp-mis))])
           ;; A cross-phase persistent module's phase levels are all run together,
           ;; which means also running all levels of the modules that it requires
           (run-module-instance! mi ns #:run-phase 0 #:skip-run? #f #:otherwise-available? #f
                                 #:all-levels? #t))
         (for ([mi (in-list (reverse mis))])
           (run-module-instance! mi ns #:run-phase run-phase #:skip-run? #f #:otherwise-available? #f #:recur? #f))
         ;; In case instantiation added more reflectively:
         (loop))))))

(define (namespace-primitive-module-visit! ns name)
  (define mi (namespace->module-instance ns (make-resolved-module-path name) 0))
  (run-module-instance! mi ns #:run-phase 1 #:skip-run? #f #:otherwise-available? #t))

(define (namespace-clear-shifted-requires! ns mod-name)
  (hash-remove! (namespace-module-instance-shifted-requires ns) mod-name))

(define (build-module-instance-shifted-requires ns m mpi name)
  (define requires (module-requires m))
  (define recur-requires (module-recur-requires m))
  (define flattened-requires (module-flattened-requires m))
  (define freshen-cache (make-hasheq))
  (if (not flattened-requires)
      (for/list ([phase+mpis (in-list requires)]
                 [recurs (in-list recur-requires)]
                 [resolved-paths (in-list (namespace-find-shifted-requires ns name requires))])
        (cons (car phase+mpis)
              (for/list ([req-mpi (in-list (cdr phase+mpis))]
                         [recur (in-list recurs)]
                         [resolved-path (in-list resolved-paths)])
                (and recur
                     (module-path-index-shift/resolved req-mpi
                                                       (module-self m)
                                                       mpi
                                                       freshen-cache
                                                       resolved-path)))))
      (for/list ([mpi+phases (in-list flattened-requires)]
                 [resolved-path (in-list (namespace-find-shifted-requires ns name flattened-requires
                                                                          #:flattened? #t))])
        (define req-mpi (vector-ref mpi+phases 0))
        (define new-req-mpi (module-path-index-shift/resolved req-mpi
                                                              (module-self m)
                                                              mpi
                                                              freshen-cache
                                                              resolved-path))
        (vector-immutable new-req-mpi
                          (vector-ref mpi+phases 1)))))

(define (namespace-find-shifted-requires ns name requires
                                         #:flattened? [flattened? #f])
  (define bx (hash-ref (namespace-module-instance-shifted-requires ns) name #f))
  (or (and bx (unbox bx))
      (if (not flattened?)
          (for/list ([phase+mpis (in-list requires)])
            (for/list ([mpi (in-list (cdr phase+mpis))])
              #f))
          (for/list ([mpi+phases (in-list requires)])
            #f))))

(define (namespace-shifted-requires-box ns name)
  ;; The indirection through a box allows resolutions to be shared alongside
  ;; attached module declarations
  (or (hash-ref (namespace-module-instance-shifted-requires ns) name #f)
      (let ([bx (box #f)])
        (hash-set! (namespace-module-instance-shifted-requires ns) name bx)
        bx)))

(define (namespace-save-shifted-requires! ns m name shifted-requires)
  (define bx (namespace-shifted-requires-box ns name))
  (unless (unbox bx)
    (define (resolve mpi)
      ;; keep only the resolved path, and keep only for filesystem paths;
      ;; note that module-expansion instances can get an mpi that maps to
      ;; an `'expanded` symbol, and we don't want to keep that  
      (define r (and mpi (module-path-index-resolve mpi)))
      (and r
           (let ([name (resolved-module-path-name r)])
             (and (or (path? name)
                      (and (pair? name) (path? (car name))))
                  r))))
    (set-box! bx
              (if (not (module-flattened-requires m))
                  (for/list ([phase+mpis (in-list shifted-requires)])
                    (for/list ([mpi (in-list (cdr phase+mpis))])
                      (resolve mpi)))
                  (for/list ([mpi+phases (in-list shifted-requires)])
                    (define mpi (vector-ref mpi+phases 0))
                    (resolve mpi))))))

(define (namespace-copy-shifted-requires! dest-namespace src-namespace name)
  (define bx (namespace-shifted-requires-box src-namespace name))
  (hash-set! (namespace-module-instance-shifted-requires dest-namespace) name bx))

;; ----------------------------------------

(define (namespace-module-use->module+linklet-instances ns mu 
                                                        #:shift-from [shift-from #f]
                                                        #:shift-to [shift-to #f]
                                                        #:phase-shift phase-shift
                                                        #:resolution-cache [module-use-resolution-cache #f])
  (define mod (module-use-module mu))
  (define use-name
    (or (and module-use-resolution-cache
             (hash-ref module-use-resolution-cache mod #f))
        (let ([name (module-path-index-resolve
                     (if shift-from
                         (module-path-index-shift mod shift-from shift-to)
                         mod))])
          (when module-use-resolution-cache
            (hash-set! module-use-resolution-cache mod name))
          name)))
  (define mi
    (namespace->module-instance ns 
                                use-name
                                phase-shift
                                #:complain-on-failure? #t))
  (define m-ns (module-instance-namespace mi))
  (define d (or (small-hash-ref (namespace-phase-level-to-definitions m-ns) (module-use-phase mu) #f)
                (let ([m (module-instance-module mi)])
                  ;; A cross-phase persistent module's phase levels other than 0 are
                  ;; run on demand
                  (and m
                       (module-cross-phase-persistent? m)
                       (not (module-instance-all-levels-started? mi))
                       (begin
                         (cross-phase-module-instance-run-all-levels! mi)
                         (small-hash-ref (namespace-phase-level-to-definitions m-ns) (module-use-phase mu) #f))))))
  (if d
      (values mi (definitions-variables d))
      (error 'eval (string-append "namespace mismatch: phase level not found;\n"
                                  "  module: ~a\n"
                                  "  instance phase: ~a\n"
                                  "  phase level: ~a\n"
                                  "  found phase levels: ~a")
             mod
             (namespace-0-phase m-ns)
             (module-use-phase mu)
             (small-hash-keys (namespace-phase-level-to-definitions m-ns)))))

;; ----------------------------------------

(define (module-compute-access! m)
  (define access
    (for/fold ([access #hasheqv()]) ([(phase+space at-phase+space) (in-hash (module-provides m))])
      (define phase (phase+space-phase phase+space))
      (define phase-access
        (for/fold ([phase-access (hash-ref access phase #hasheq())])
                  ([(sym binding/p) (in-hash at-phase+space)])
          (hash-set phase-access
                    (module-binding-sym (provided-as-binding binding/p))
                    (if (provided-as-protected? binding/p)
                        'protected
                        'provided))))
      (hash-set access phase phase-access)))
  (set-module-access! m access)
  access)

;; ----------------------------------------

(define (module-instances->indented-module-names mi seen-list)
  (let ([mi->name (lambda (mi)
                    (format "\n   ~a" (module-path-index-resolve
                                       (namespace-mpi (module-instance-namespace mi)))))])
    (cons
     (mi->name mi)
     (let loop ([seen-list seen-list])
       (cond
         [(null? seen-list) '()]
         [(eq? mi (car seen-list))
          (list (mi->name mi))]
         [else
          (cons (mi->name (car seen-list)) (loop (cdr seen-list)))])))))
