#lang racket/base
(require racket/private/place-local
         ffi/unsafe/atomic
         "../common/set.rkt"
         "../common/scope-set.rkt"
         "../compile/serialize-property.rkt"
         "../compile/serialize-state.rkt"
         "../common/memo.rkt"
         "../common/inline.rkt"
         "syntax.rkt"
         "binding-table.rkt"
         "taint-object.rkt"
         "taint.rkt"
         "../common/phase.rkt"
         "fallback.rkt"
         "datum-map.rkt"
         "cache.rkt")

(provide new-scope
         make-interned-scope
         new-multi-scope
         add-scope
         add-scopes
         remove-scope
         remove-scopes
         flip-scope
         flip-scopes
         push-scope

         syntax-e ; handles lazy scope and taint propagation

         syntax-scope-set
         syntax-any-scopes?
         syntax-any-macro-scopes?

         syntax-shift-phase-level

         syntax-swap-scopes

         add-binding-in-scopes!
         add-bulk-binding-in-scopes!

         propagation-mpi-shift ; for use by "binding.rkt"

         resolve

         bound-identifier=?

         top-level-common-scope

         deserialize-scope
         deserialize-scope-fill!
         deserialize-representative-scope
         deserialize-representative-scope-fill!
         deserialize-multi-scope
         deserialize-phaseless-multi-scope
         deserialize-shifted-multi-scope

         make-shifted-multi-scope-phaseless!
         shifted-multi-scope-phaseless?
         phaseless-representatives
         phaseless-normalize-scopes

         generalize-scope

         scope?
         scope<?
         shifted-multi-scope?
         shifted-multi-scope<?

         interned-scope?
         interned-scope-key

         interned-scope-symbols
         interned-scopes
         syntax-has-interned-scope?

         scope-place-init!)

(module+ for-debug
  (provide (struct-out scope)
           scope-id
           (struct-out interned-scope)
           (struct-out multi-scope)
           (struct-out representative-scope)
           scope-set-at-fallback
           shifted-multi-scope-add-binding-phases))

;; A scope represents a distinct "dimension" of binding. We can attach
;; the bindings for a set of scopes to an arbitrary scope in the set;
;; we pick the most recently allocated scope to make a binding search
;; faster and to improve GC, since non-nested binding contexts will
;; generally not share a most-recent scope.

;; The `scope-base` parent has `id` (internal scope identity as an
;; exact rational; used for sorting) and `key` (for hashing scope sets)
(struct scope scope-base (kind           ; 'macro for macro-introduction scopes, otherwise treated as debug info
                          [binding-table #:mutable]) ; see "binding-table.rkt"
  #:authentic
  ;; Custom printer:
  #:property prop:custom-write
  (lambda (sc port mode)
    (write-string "#<scope:" port)
    (display (scope-id sc) port)
    (write-string ":" port)
    (display (scope-kind sc) port)
    (write-string ">" port))
  #:property prop:serialize
  (lambda (s ser-push! state)
    (unless (set-member? (serialize-state-reachable-scopes state) s)
      (error "internal error: found supposedly unreachable scope"))
    (cond
      [(eq? s top-level-common-scope)
       (ser-push! 'tag '#:scope)]
      [else
       (ser-push! 'tag '#:scope+kind)
       (ser-push! (scope-kind s))]))
  #:property prop:serialize-fill!
  (lambda (s ser-push! state)
    (cond
      [(binding-table-empty? (scope-binding-table s))
       (ser-push! 'tag #f)]
      [else
       (ser-push! 'tag '#:scope-fill!)
       (ser-push! (binding-table-prune-to-reachable (scope-binding-table s) state))]))
  #:property prop:reach-scopes
  (lambda (s extra-shifts reach)
    ;; the `bindings` field is handled via `prop:scope-with-bindings`
    (void))
  #:property prop:scope-with-bindings
  (lambda (s get-reachable-scopes extra-shifts reach register-trigger reach-implicitly report-shifts)
    (binding-table-register-reachable (scope-binding-table s)
                                      get-reachable-scopes
                                      extra-shifts
                                      reach
                                      register-trigger
                                      reach-implicitly
                                      report-shifts)))

(define deserialize-scope
  (case-lambda
    [() top-level-common-scope]
    [(kind)
     (make-scope (new-deserialize-scope-id!) kind)]))

(define (scope-id s) (scope-base-id s))

(define (make-scope id kind)
  (scope id (make-scope-key id) kind empty-binding-table))

(define (deserialize-scope-fill! s bt)
  (set-scope-binding-table! s bt))

;; An "interned scope" is a scope identified by an interned symbol that is
;; consistent across both module instantiations and bytecode unmarshalling.
;; Creating an interned scope with the same symbol will always produce the
;; same scope.
(struct interned-scope scope (key)  ; symbolic key used for interning
  #:authentic
  #:property prop:custom-write
  (lambda (sc port mode)
    (write-string "#<scope:" port)
    (display (scope-id sc) port)
    (write-string ":" port)
    (display (scope-kind sc) port)
    (write-string " " port)
    (display (interned-scope-key sc) port)
    (write-string ">" port))
  #:property prop:serialize
  (lambda (s ser-push! state)
    (unless (set-member? (serialize-state-reachable-scopes state) s)
      (error "internal error: found supposedly unreachable scope"))
    (ser-push! 'tag '#:interned-scope)
    (ser-push! (interned-scope-key s))))

;; A "multi-scope" represents a group of scopes, each of which exists
;; only at a specific phase, and each in a distinct phase. This
;; infinite group of scopes is realized on demand. A multi-scope is
;; used to represent the inside of a module, where bindings in
;; different phases are distinguished by the different scopes within
;; the module's multi-scope.
;;
;; To compute a syntax's set of scopes at a given phase, the
;; phase-specific representative of the multi scope is combined with
;; the phase-independent scopes. Since a multi-scope corresponds to
;; a module, the number of multi-scopes in a syntax is expected to
;; be small.
(struct multi-scope (id       ; identity
                     name     ; for debugging
                     scopes   ; box of table: phase -> representative-scope
                     shifted  ; box of table: interned shifted-multi-scopes for non-label phases
                     label-shifted ; box of table: interned shifted-multi-scopes for label phases
                     [phaseless #:mutable]) ; #f or list of non-canonical representatives; see below
  #:authentic
  #:sealed
  #:property prop:serialize
  (lambda (ms ser-push! state)
    (ser-push! 'tag (if (multi-scope-phaseless ms) '#:phaseless-multi-scope '#:multi-scope))
    (ser-push! (multi-scope-name ms))
    ;; Prune to reachable representative scopes
    (define multi-scope-tables (serialize-state-multi-scope-tables state))
    (ser-push! (or (hash-ref multi-scope-tables (multi-scope-scopes ms) #f)
                   (let ([ht (for/hasheqv ([(phase sc) (in-hash (unbox (multi-scope-scopes ms)))]
                                           #:when (or (set-member? (serialize-state-reachable-scopes state) sc)
                                                      (set-member? (serialize-state-implicitly-reachable-scopes state) sc)))
                               (values phase sc))])
                     (hash-set! multi-scope-tables (multi-scope-scopes ms) ht)
                     ht))))
  #:property prop:reach-scopes
  (lambda (s extra-shifts reach)
    ;; the `scopes` field is handled via `prop:scope-with-bindings`
    (void))
  #:property prop:scope-with-bindings
  (lambda (ms get-reachable-scopes bulk-shifts reach register-trigger reach-implicitly report-shifts)
    ;; This scope is reachable via its multi-scope, but it only
    ;; matters if it's reachable through a binding (otherwise it
    ;; can be re-generated later). We don't want to keep a scope
    ;; that can be re-generated, because pruning it makes
    ;; compilation more deterministic relative to other
    ;; compilations that involve a shared module. If the scope
    ;; itself has any bindings, then we count it as reachable
    ;; through a binding (which is an approxmation, because
    ;; other scopes in the binding may be unreachable, but it
    ;; seems good enough for determinism).
    ;; To make that work, `binding-table-register-reachable`
    ;; needs to recognize representative scopes and treat
    ;; them differently, hence `prop:implicitly-reachable`.
    (for ([sc (in-hash-values (unbox (multi-scope-scopes ms)))])
      (unless (binding-table-empty? (scope-binding-table sc))
        (reach sc bulk-shifts)))))

(define (deserialize-multi-scope name scopes)
  (multi-scope (new-deserialize-scope-id!) name (box scopes) (box (hasheqv)) (box (hash)) #f))

(define (deserialize-phaseless-multi-scope name scopes)
  (define ms (deserialize-multi-scope name scopes))
  (set-multi-scope-phaseless! ms (multi-scope-non-canonical-representatives ms))
  ms)

;; A "phaseless" multi-scope is used for the inside of a module that
;; is declared `#:unsafe-cross-phase-persistent`. In such a module, no
;; symbol is bound differently at different phases. After the module
;; is expanded, its
;; multi-scope is converted to phaseless mode, which means that all of
;; its representatives (one for each phase, as created during
;; expansion) are treated as the same scope, and that scope is part of
;; an identifier's scope set at every phase and with every phase shift.
;; The canonical representative is the one for phase 0; bindings that
;; were recorded with another representative, such as phase-1
;; bindings, are found by also consulting the binding tables of the
;; other representatives and normalizing scope sets to use the
;; canonical representative.
(define (multi-scope-canonical-representative ms)
  (multi-scope-to-scope-at-phase ms 0))

(define (multi-scope-non-canonical-representatives ms)
  (for/list ([(phase sc) (in-hash (unbox (multi-scope-scopes ms)))]
             #:unless (eqv? phase 0))
    sc))

(define (make-shifted-multi-scope-phaseless! sms)
  (define ms (shifted-multi-scope-multi-scope sms))
  (multi-scope-canonical-representative ms) ; make sure it exists
  (set-multi-scope-phaseless! ms (multi-scope-non-canonical-representatives ms))
  ;; Cached resolutions and normalizations may be wrong now:
  (hash-clear! normalized-scope-sets)
  (clear-resolve-cache!))

(define (shifted-multi-scope-phaseless? sms)
  (and (multi-scope-phaseless (shifted-multi-scope-multi-scope sms)) #t))

;; Returns a list of non-canonical representatives for phaseless
;; multi-scopes in `smss`; normally, the result is empty
(define (phaseless-representatives smss)
  (for/fold ([reps null]) ([sms (in-set smss)])
    (define l (multi-scope-phaseless (shifted-multi-scope-multi-scope sms)))
    (if (pair? l)
        (append l reps)
        reps)))

;; Replace each non-canonical representative of a phaseless
;; multi-scope within `scs` by the corresponding canonical
;; representative; `pl-reps` only says whether any are relevant.
;; The result depends only on `scs`. (An identifier without a given phaseless multi-scope
;; has neither its canonical nor its non-canonical representatives,
;; so replacing them doesn't change whether `scs` is a subset of the
;; identifier's scopes.) That makes the result cacheable per set, and
;; binding tables keep returning the same sets, so most calls are a
;; table lookup instead of a remove and an add. The table must be an
;; ephemeron table, since a set that needs no change maps to itself.
(define-place-local normalized-scope-sets (make-ephemeron-hasheq))

(define (phaseless-normalize-scopes scs pl-reps)
  (cond
    [(or (not scs) (null? pl-reps)) scs]
    [(hash-ref normalized-scope-sets scs #f) => (lambda (n) n)]
    [else
     (define n
       (for/fold ([n scs]) ([sc (in-scope-set scs)])
         (if (and (representative-scope? sc)
                  (multi-scope-phaseless (representative-scope-owner sc))
                  (not (eqv? 0 (representative-scope-phase sc))))
             (scope-set-add (scope-set-remove n sc)
                            (multi-scope-canonical-representative (representative-scope-owner sc)))
             n)))
     (hash-set! normalized-scope-sets scs n)
     n]))

(struct representative-scope scope (owner   ; a multi-scope for which this one is a phase-specific identity
                                    phase)  ; phase of this scope
  #:authentic
  #:mutable ; to support serialization
  #:property prop:custom-write
  (lambda (sc port mode)
    (write-string "#<scope:" port)
    (display (scope-id sc) port)
    (when (representative-scope-owner sc)
      (write-string "=" port)
      (display (multi-scope-id (representative-scope-owner sc)) port))
    (write-string "@" port)
    (display (representative-scope-phase sc) port)
    (write-string ">" port))
  #:property prop:serialize
  (lambda (s ser-push! state)
    (ser-push! 'tag '#:representative-scope)
    (ser-push! (scope-kind s))
    (ser-push! (representative-scope-phase s)))
  #:property prop:serialize-fill!
  (lambda (s ser-push! state)
    (ser-push! 'tag '#:representative-scope-fill!)
    (if (set-member? (serialize-state-reachable-scopes state) s)
        (ser-push! (binding-table-prune-to-reachable (scope-binding-table s) state))
        ;; only implicitly reachable, so we don't need bindings
        (ser-push! empty-binding-table))
    (ser-push! (representative-scope-owner s)))
  #:property prop:reach-scopes
  (lambda (s bulk-shifts reach)
    ;; the inherited `bindings` field is handled via `prop:scope-with-bindings`
    (reach (representative-scope-owner s) bulk-shifts))
  ;; Used by `binding-table-register-reachable`:
  #:property prop:implicitly-reachable #t)

(define (deserialize-representative-scope kind phase)
  (define id (new-deserialize-scope-id!))
  (define v (representative-scope id (make-scope-key id) kind #f #f phase))
  v)

(define (deserialize-representative-scope-fill! s bt owner)
  (deserialize-scope-fill! s bt)
  (set-representative-scope-owner! s owner))

(struct shifted-multi-scope (phase        ; non-label phase shift or shifted-to-label-phase
                             multi-scope) ; a multi-scope
  #:authentic
  #:sealed
  #:property prop:custom-write
  (lambda (sms port mode)
    (write-string "#<scope:" port)
    (display (multi-scope-id (shifted-multi-scope-multi-scope sms)) port)
    (write-string "@" port)
    (display (shifted-multi-scope-phase sms) port)
    (write-string ">" port))
  #:property prop:serialize
  (lambda (sms ser-push! state)
    (ser-push! 'tag '#:shifted-multi-scope)
    (ser-push! (shifted-multi-scope-phase sms))
    (ser-push! (shifted-multi-scope-multi-scope sms)))
  #:property prop:reach-scopes
  (lambda (sms bulk-shifts reach)
    (reach (shifted-multi-scope-multi-scope sms) bulk-shifts)))

(define (deserialize-shifted-multi-scope phase multi-scope)
  (intern-shifted-multi-scope phase multi-scope))

(define (intern-shifted-multi-scope phase multi-scope)
  (define (transaction-loop boxed-table key make)
    (or (hash-ref (unbox boxed-table) phase #f)
        (let* ([val (make)]
               [current (unbox boxed-table)]
               [next (hash-set current key val)])
          (if (box-cas! boxed-table current next)
              val
              (transaction-loop boxed-table key make)))))
  (cond
   [(phase? phase)
    ;; `eqv?`-hashed by phase
    (or (hash-ref (unbox (multi-scope-shifted multi-scope)) phase #f)
        (transaction-loop (multi-scope-shifted multi-scope)
                          phase
                          (lambda () (shifted-multi-scope phase multi-scope))))]
   [else
    ;; `equal?`-hashed by shifted-to-label-phase
    (or (hash-ref (unbox (multi-scope-label-shifted multi-scope)) phase #f)
        (transaction-loop (multi-scope-label-shifted multi-scope)
                          phase
                          (lambda () (shifted-multi-scope phase multi-scope))))]))

;; A `shifted-to-label-phase` record in the `phase` field of a
;; `shifted-multi-scope` makes the shift reversible; when we're
;; looking up the label phase, then use the representative scope at
;; phase `from`; when we're looking up a non-label phase, there is no
;; corresponding representative scope
(struct shifted-to-label-phase (from) #:prefab)

;; Each new scope increments the counter, so we can check whether one
;; scope is newer than another. Ids must also be unique among all
;; scopes that can meet in a set. Scopes defined at the top level of
;; the expander, such as `core-scope`, are shared by all places on
;; Racket CS, so the counter is shared by all places, too, and it is
;; updated with CAS. On Racket BC, each place has its own expander
;; instance and so its own counter, which is enough, since syntax
;; objects cannot move between places.
(define id-counter (box 0))
(define (new-scope-id!)
  (define c (unbox* id-counter))
  (cond
    [(box-cas! id-counter c (add1 c))
     (add1 c)]
    [else
     (new-scope-id!)]))

(define (new-deserialize-scope-id!)
  ;; negative scope ensures that new scopes are recognized as such by
  ;; having a larger id
  (- (new-scope-id!)))

(define (make-representative-scope-id scope-id phase)
  ;; keep a representative scope's age in line with the enclosing multi-scope's
  ;; age, and make it deterministic for the phase
  (cond
    [(eqv? phase 0) (+ scope-id 1/2)]
    [(not phase) (+ scope-id 7/8)]
    [(phase . > . 0) (+ scope-id (/ 1 (+ 2 phase)))] ; in (0, 1/3]
    [else (+ scope-id 1/2 (/ 1 (- 2 phase)))])) ; (1/2, 3/4]

;; A shared "outside-edge" scope for all top-level contexts
(define top-level-common-scope (make-scope 0 'module))

(define (new-scope kind)
  (make-scope (new-scope-id!) kind))

;; The intern table used for interned scopes. A lock is needed for
;; updates to enable `hash-keys` and `in-hash-values. Furthermore,
;; locked access to the table must be uninterruptible so that the
;; table is not left locked if the expansion thread is killed.
(define-place-local interned-scopes-table (make-ephemeron-hasheq))
(define-place-local interned-scopes-table-lock (make-uninterruptible-lock))

(define (interned-scope-symbols)
  (uninterruptible-lock-acquire interned-scopes-table-lock)
  (define keys (hash-keys interned-scopes-table))
  (uninterruptible-lock-release interned-scopes-table-lock)
  keys)

(define (interned-scopes)
  (uninterruptible-lock-acquire interned-scopes-table-lock)
  (define scs (for/seteq ([s (in-hash-values interned-scopes-table)])
                s))
  (uninterruptible-lock-release interned-scopes-table-lock)
  scs)

(define (scope-place-init!)
  (set! normalized-scope-sets (make-ephemeron-hasheq))
  (set! interned-scopes-table (make-ephemeron-hasheq))
  (set! interned-scopes-table-lock (make-uninterruptible-lock)))

(define (make-interned-scope sym)
  (define (make)
    ;; interned scopes are reused by unmarshalled code and are generally unlikely to be a good
    ;; target for bindings, so `scope-set-max` skips them; they sort as newer than all other
    ;; scopes, which keeps adding and removing them cheap
    (define id (+ interned-scope-id-base (new-scope-id!)))
    (interned-scope id (make-scope-key id) 'interned empty-binding-table sym))
  (cond
    [(hash-ref interned-scopes-table sym #f)
     => (lambda (s) s)]
    [else
     (define new (make))
     (uninterruptible-lock-acquire interned-scopes-table-lock)
     (define s (or (hash-ref interned-scopes-table sym #f)
                   (begin
                     (hash-set! interned-scopes-table sym new)
                     new)))
     (uninterruptible-lock-release interned-scopes-table-lock)
     s]))

(define (syntax-has-interned-scope? s)
  (for/or ([sc (in-scope-set (syntax-scopes s))])
    (interned-scope? sc)))

(define (new-multi-scope [name #f])
  (intern-shifted-multi-scope 0 (multi-scope (new-scope-id!) name (box (hasheqv)) (box (hasheqv)) (box (hash)) #f)))

(define (multi-scope-to-scope-at-phase ms phase)
  ;; Get the identity of `ms` at phase`
  (let ([scopes (unbox (multi-scope-scopes ms))])
    (or (hash-ref scopes phase #f)
        (let* ([id (make-representative-scope-id
                    (multi-scope-id ms)
                    phase)]
               [s (representative-scope id
                                       (make-scope-key id)
                                       'module
                                       empty-binding-table
                                       ms phase)])
          (if (box-cas! (multi-scope-scopes ms) scopes (hash-set scopes phase s))
              s
              (multi-scope-to-scope-at-phase ms phase))))))

(define (scope>? sc1 sc2)
  ((scope-id sc1) . > . (scope-id sc2)))
(define (scope<? sc1 sc2)
  ((scope-id sc1) . < . (scope-id sc2)))

(define (shifted-multi-scope<? sms1 sms2)
  (define ms1 (shifted-multi-scope-multi-scope sms1))
  (define ms2 (shifted-multi-scope-multi-scope sms2))
  (if (eq? ms1 ms2)
      (let ([p1 (shifted-multi-scope-phase sms1)]
            [p2 (shifted-multi-scope-phase sms2)])
        (cond
         [(shifted-to-label-phase? p1)
          (cond
           [(shifted-to-label-phase? p2)
            (phase<? (shifted-to-label-phase-from p1) (shifted-to-label-phase-from p2))]
           [else #f])]
         [(shifted-to-label-phase? p2) #t]
         [else (phase<? p1 p2)]))
      ((multi-scope-id ms1) . < . (multi-scope-id ms2))))

;; Adding, removing, or flipping a scope is propagated
;; lazily to subforms
(define-inline (apply-scope s sc op sms-op prop-op)
  (define content* (syntax-content* s))
  (define content (if (modified-content? content*)
                      (modified-content-content content*)
                      content*))
  (if (shifted-multi-scope? sc)
      (struct-copy syntax s
                   [shifted-multi-scopes (fallback-update-first (syntax-shifted-multi-scopes s)
                                                                (lambda (smss)
                                                                  (sms-op (fallback-first smss) sc)))]
                   [content* (if (datum-has-elements? content)
                                 (let ([prop (prop-op (and (modified-content? content*)
                                                           (modified-content-scope-propagations+taint content*))
                                                      sc
                                                      (syntax-scopes s)
                                                      (syntax-shifted-multi-scopes s)
                                                      (syntax-mpi-shifts s))])
                                   (if prop
                                       (modified-content content prop)
                                       content))
                                 content*)])
      (struct-copy syntax s
                   [scopes (op (syntax-scopes s) sc)]
                   [content* (if (datum-has-elements? content)
                                 (let ([prop (prop-op (and (modified-content? content*)
                                                           (modified-content-scope-propagations+taint content*))
                                                      sc
                                                      (syntax-scopes s)
                                                      (syntax-shifted-multi-scopes s)
                                                      (syntax-mpi-shifts s))])
                                   (if prop
                                       (modified-content content prop)
                                       content))
                                 content*)])))

(define (syntax-propagated-content* s)
  (define content* (syntax-content* s))
  (cond
    [(not (modified-content? content*))
     content*]
    [else
     (define prop (modified-content-scope-propagations+taint content*))
     (cond
       [(or (propagation? prop)
            (taint-needs-propagate? prop))
        (define content (modified-content-content content*))
        (define new-content
          (cond
            [(propagation? prop)
             ;; Siblings often start from the same scope set, so they can
             ;; share the result of propagating to it; remember the most
             ;; recent one. That sharing matters for memory use in deep
             ;; expansions, such as nested `let`s from a many-argument `or`.
             (define last-scs #f)
             (define last-new-scs #f)
             (define (apply-to-scopes scs)
               (cond
                 [(eq? scs last-scs) last-new-scs]
                 [else
                  (define new-scs (propagation-apply prop scs s))
                  (set! last-scs scs)
                  (set! last-new-scs new-scs)
                  new-scs]))
             (non-syntax-map content
                             (lambda (tail? x) x)
                             (lambda (sub-s)
                               (define sub-content* (syntax-content* sub-s))
                               (define sub-content (if (modified-content? sub-content*)
                                                       (modified-content-content sub-content*)
                                                       sub-content*))
                               (define scope-propagations+taint
                                 (propagation-merge
                                  sub-content
                                  prop
                                  (and (modified-content? sub-content*)
                                       (modified-content-scope-propagations+taint sub-content*))
                                  (syntax-scopes sub-s)
                                  (syntax-shifted-multi-scopes sub-s)
                                  (syntax-mpi-shifts sub-s)))
                               (struct-copy syntax sub-s
                                            [scopes (apply-to-scopes (syntax-scopes sub-s))]
                                            [shifted-multi-scopes (propagation-apply-shifted
                                                                   prop
                                                                   (syntax-shifted-multi-scopes sub-s)
                                                                   s)]
                                            [mpi-shifts (propagation-apply-mpi-shifts
                                                         prop
                                                         (syntax-mpi-shifts sub-s)
                                                         s)]
                                            [inspector (propagation-apply-inspector
                                                        prop
                                                        (syntax-inspector sub-s))]
                                            [content* (if scope-propagations+taint
                                                          (modified-content sub-content scope-propagations+taint)
                                                          sub-content)])))]
            [else
             (non-syntax-map content
                             (lambda (tail? x) x)
                             (lambda (sub-s)
                               (struct-copy/t syntax sub-s
                                              [taint (tainted-for-content
                                                      (syntax-content sub-s))])))]))
        (define new-taint (taint-propagated (if (propagation? prop)
                                                (propagation-taint prop)
                                                prop)))
        (define new-content* (if new-taint
                                 (modified-content new-content new-taint)
                                 new-content))
        (if (syntax-content*-cas! s content* new-content*)
            new-content*
            ;; some other thread beat us to it?
            (syntax-propagated-content* s))]
       [else content*])]))

(define (syntax-e s)
  (define e (syntax-content* s))
  (cond
    ;; Shortcut for most common case:
    [(symbol? e) e]
    ;; General case:
    [else
     (define content* (syntax-propagated-content* s))
     (if (modified-content? content*)
         (modified-content-content content*)
         content*)]))

;; When a representative-scope is manipulated, we want to
;; manipulate the multi scope, instead (at a particular
;; phase shift)
(define (generalize-scope sc)
  (if (representative-scope? sc)
      (intern-shifted-multi-scope (representative-scope-phase sc)
                                  (representative-scope-owner sc))
      sc))

(define (add-scope s sc)
  (apply-scope s (generalize-scope sc) scope-set-add set-add propagation-add))

(define (add-scopes s scs)
  (cond
    [(null? scs) s]
    [(null? (cdr scs)) (add-scope s (car scs))]
    [(for/and ([sc (in-list scs)])
       (and (scope? sc) (not (representative-scope? sc))))
     ;; Like `remove-scopes`, apply all at once; adding one at a time
     ;; would copy the set for each scope older than the newest
     (apply-scope-ops s (list->scope-ops scs 'add))]
    [else
     (for/fold ([s s]) ([sc (in-list scs)])
       (add-scope s sc))]))

(define (remove-scope s sc)
  (apply-scope s (generalize-scope sc) scope-set-remove set-remove propagation-remove))

;; Removing several scopes at once builds the pending operations for
;; propagation with one merge, instead of one insertion per scope
(define (remove-scopes s scs)
  (cond
    [(null? scs) s]
    [(null? (cdr scs)) (remove-scope s (car scs))]
    [(for/and ([sc (in-list scs)])
       (and (scope? sc) (not (representative-scope? sc))))
     (apply-scope-ops s (list->scope-ops scs 'remove))]
    [else
     ;; Multi-scopes are tracked separately from other scopes
     (for/fold ([s s]) ([sc (in-list scs)])
       (remove-scope s sc))]))

;; Apply sorted add or remove operations on (non-multi) scopes
(define (apply-scope-ops s ops)
  (define content* (syntax-content* s))
  (define content (if (modified-content? content*)
                      (modified-content-content content*)
                      content*))
  (struct-copy syntax s
               [scopes (scope-set-apply-ops (syntax-scopes s) ops)]
               [content* (if (datum-has-elements? content)
                             (let ([prop (propagation-ops (and (modified-content? content*)
                                                               (modified-content-scope-propagations+taint content*))
                                                          ops
                                                          (syntax-scopes s)
                                                          (syntax-shifted-multi-scopes s)
                                                          (syntax-mpi-shifts s))])
                               (if prop
                                   (modified-content content prop)
                                   content))
                             content*)]))

(define (set-flip s e)
  (if (set-member? s e)
      (set-remove s e)
      (set-add s e)))

(define (flip-scope s sc)
  (apply-scope s (generalize-scope sc) scope-set-flip set-flip propagation-flip))

(define (flip-scopes s scs)
  (for/fold ([s s]) ([sc (in-list scs)])
    (flip-scope s sc)))

;; Pushes a multi-scope to accommodate multiple top-level namespaces.
;; See "fallback.rkt".
(define (push-scope s sms)
  (define-memo-lite (push smss/maybe-fallbacks)
    (define smss (fallback-first smss/maybe-fallbacks))
    (cond
     [(set-empty? smss) (set-add smss sms)]
     [(set-member? smss sms) smss/maybe-fallbacks]
     [else (fallback-push (set-add smss sms)
                          smss/maybe-fallbacks)]))
  (syntax-map s
              (lambda (tail? x) x)
              (lambda (s d)
                (struct-copy syntax s
                             [content* (re-modify-content s d)]
                             [shifted-multi-scopes
                              (push (syntax-shifted-multi-scopes s))]))
              syntax-e))

;; ----------------------------------------

(struct propagation (prev-scs   ; owner's scopes before ops
                     prev-smss  ; owner's shifted multi scopes before ops
                     scope-ops  ; list of (cons scope (or/c 'add 'remove 'flip)); see "scope-set.rkt"
                     sms-ops    ; shifted-multi-scope -> (or/c 'add 'remove 'flip)
                     ;; mpi-shifts and inspectors are mostly
                     ;; implemented at the "binding.rkt" layer,
                     ;; but we accommodate them here
                     prev-mss   ; owner's mpi-shifts before adds
                     add-mpi-shifts ; #f or (mpi-shifts -> mpi-shifts)
                     inspector  ; #f or inspector
                     taint)    ; see "taint-object.rkt"
  #:authentic
  #:sealed
  #:property prop:propagation syntax-e
  #:property prop:propagation-taint (lambda (p) (propagation-taint p))
  #:property prop:propagation-set-taint (lambda (p v) (propagation-set-taint p v)))

(define (sms-op-compose ops sms op)
  (case op
    [(add remove) (hash-set ops sms op)]
    [else
     (define current-op (hash-ref ops sms #f))
     (case current-op
       [(add) (hash-set ops sms 'remove)]
       [(remove) (hash-set ops sms 'add)]
       [(flip) (hash-remove ops sms)]
       [else (hash-set ops sms 'flip)])]))

;; If operations cancel so that nothing is left to propagate except
;; maybe taint, then the propagation record is not needed
(define (propagation-simplify prop)
  (if (and (null? (propagation-scope-ops prop))
           (zero? (hash-count (propagation-sms-ops prop)))
           (not (propagation-inspector prop))
           (not (propagation-add-mpi-shifts prop)))
      (propagation-taint prop)
      prop))

(define (propagation-op prop sc op prev-scs prev-smss prev-mss)
  (cond
    [(propagation? prop)
     (define new-prop
       (if (shifted-multi-scope? sc)
           (struct-copy propagation prop
                        [sms-ops (sms-op-compose (propagation-sms-ops prop) sc op)])
           (struct-copy propagation prop
                        [scope-ops (scope-ops-update (propagation-scope-ops prop) sc op)])))
     (propagation-simplify new-prop)]
    [(shifted-multi-scope? sc)
     (propagation prev-scs prev-smss null (hasheq sc op)
                  prev-mss #f #f
                  prop)]
    [else
     (propagation prev-scs prev-smss (list (cons sc op)) #hasheq()
                  prev-mss #f #f
                  prop)]))

(define (propagation-ops prop ops prev-scs prev-smss prev-mss)
  (cond
    [(propagation? prop)
     (define new-prop
       (struct-copy propagation prop
                    [scope-ops (scope-ops-compose (propagation-scope-ops prop) ops)]))
     (propagation-simplify new-prop)]
    [else
     (propagation prev-scs prev-smss ops #hasheq()
                  prev-mss #f #f
                  prop)]))

(define (propagation-add prop sc prev-scs prev-smss prev-mss)
  (propagation-op prop sc 'add prev-scs prev-smss prev-mss))

(define (propagation-remove prop sc prev-scs prev-smss prev-mss)
  (propagation-op prop sc 'remove prev-scs prev-smss prev-mss))

(define (propagation-flip prop sc prev-scs prev-smss prev-mss)
  (propagation-op prop sc 'flip prev-scs prev-smss prev-mss))

(define (propagation-mpi-shift prop add inspector prev-scs prev-smss prev-mss)
  (if (propagation? prop)
      (struct-copy propagation prop
                   [add-mpi-shifts (let ([base-add (propagation-add-mpi-shifts prop)])
                                     (if (and add base-add)
                                         (lambda (mss) (add (base-add mss)))
                                         (or add base-add)))]
                   [inspector (or (propagation-inspector prop)
                                  inspector)])
      (propagation prev-scs prev-smss null #hasheq()
                   prev-mss add inspector
                   prop)))

(define (propagation-apply prop scs parent-s)
  (cond
   [(eq? (propagation-prev-scs prop) scs)
    (syntax-scopes parent-s)]
   [(null? (propagation-scope-ops prop)) scs]
   [else
    (define new-scs
      (scope-set-apply-ops scs (propagation-scope-ops prop)))
    ;; Improve sharing if the result matches the parent:
    (if (scope-set=? new-scs (syntax-scopes parent-s))
        (syntax-scopes parent-s)
        new-scs)]))

(define (propagation-apply-shifted prop smss parent-s)
  (cond
   [(eq? (propagation-prev-smss prop) smss)
    (syntax-shifted-multi-scopes parent-s)]
   [(zero? (hash-count (propagation-sms-ops prop))) smss]
   [else
    (define new-smss
      (for/fold ([smss smss]) ([(sms op) (in-immutable-hash (propagation-sms-ops prop))])
        (fallback-update-first
         smss
         (lambda (smss)
           (case op
             [(add) (set-add smss sms)]
             [(remove) (set-remove smss sms)]
             [else (set-flip smss sms)])))))
    ;; Improve sharing if the result clearly matches the parent:
    (define parent-smss (syntax-shifted-multi-scopes parent-s))
    (if (and (set? new-smss)
             (set? parent-smss)
             (set=? new-smss parent-smss))
        parent-smss
        new-smss)]))

(define (propagation-apply-mpi-shifts prop mss parent-s)
  (cond
   [(eq? (propagation-prev-mss prop) mss)
    (syntax-mpi-shifts parent-s)]
   [else
    (define add (propagation-add-mpi-shifts prop))
    (if add
        (add mss)
        mss)]))

(define (propagation-apply-inspector prop i)
  (or i (propagation-inspector prop)))

(define (propagation-set-taint prop t)
  (if (propagation? prop)
      (struct-copy propagation prop
                   [taint t])
      t))

(define (propagation-merge content prop base-prop prev-scs prev-smss prev-mss)
  (cond
   [(not (datum-has-elements? content))
    (if (propagation-taint prop)
        'tainted
        base-prop)]
   [(not (propagation? base-prop))
    (cond
     [(and (eq? (propagation-prev-scs prop) prev-scs)
           (eq? (propagation-prev-smss prop) prev-smss)
           (eq? (propagation-prev-mss prop) prev-mss)
           (eq? (propagation-taint prop) base-prop))
      prop]
     [else
      (propagation prev-scs
                   prev-smss
                   (propagation-scope-ops prop)
                   (propagation-sms-ops prop)
                   prev-mss
                   (propagation-add-mpi-shifts prop)
                   (propagation-inspector prop)
                   (if (propagation-taint prop)
                       'tainted/need-propagate
                       base-prop))])]
   [else
    (define new-ops
      (scope-ops-compose (propagation-scope-ops base-prop) (propagation-scope-ops prop)))
    (define new-sms-ops
      (for/fold ([ops (propagation-sms-ops base-prop)]) ([(sms op) (in-immutable-hash (propagation-sms-ops prop))])
        (sms-op-compose ops sms op)))
    (define add (propagation-add-mpi-shifts prop))
    (define base-add (propagation-add-mpi-shifts base-prop))
    (define new-taint
      (if (or (propagation-taint prop)
              (propagation-taint base-prop))
          'tainted/need-propagate
          (propagation-taint base-prop)))
    (if (and (null? new-ops)
             (zero? (hash-count new-sms-ops))
             (not add)
             (not base-add)
             (not (propagation-inspector prop))
             (not (propagation-inspector base-prop)))
        new-taint
        (struct-copy propagation base-prop
                     [scope-ops new-ops]
                     [sms-ops new-sms-ops]
                     [add-mpi-shifts (if (and add base-add)
                                         (lambda (mss) (add (base-add mss)))
                                         (or add base-add))]
                     [inspector (or (propagation-inspector base-prop)
                                    (propagation-inspector prop))]
                     [taint new-taint]))]))

;; ----------------------------------------

;; To shift a syntax's phase, we only have to shift the phase
;; of any phase-specific scopes. The bindings attached to a
;; scope must be represented in such a way that the binding
;; shift is implicit via the phase in which the binding
;; is resolved.
(define (shift-multi-scope sms delta)
  (cond
   [(zero-phase? delta)
    ;; No-op shift
    sms]
   [(multi-scope-phaseless (shifted-multi-scope-multi-scope sms))
    ;; Phase shifts do not affect a phaseless multi-scope
    sms]
   [(label-phase? delta)
    (cond
     [(shifted-to-label-phase? (shifted-multi-scope-phase sms))
      ;; Shifting to the label phase moves only phase 0, so
      ;; drop a scope that is already collapsed to phase #f
      #f]
     [else
      ;; Move the current phase 0 to the label phase, which
      ;; means recording the negation of the current phase
      (intern-shifted-multi-scope (shifted-to-label-phase (phase- 0 (shifted-multi-scope-phase sms)))
                                  (shifted-multi-scope-multi-scope sms))])]
   [(shifted-to-label-phase? (shifted-multi-scope-phase sms))
    ;; Numeric shift on bindings in phase #f
    (define from (shifted-to-label-phase-from (shifted-multi-scope-phase sms)))
    (intern-shifted-multi-scope (shifted-to-label-phase (phase+ delta from))
                                (shifted-multi-scope-multi-scope sms))]
   [else
    ;; Numeric shift added to an existing numeric shift
    (intern-shifted-multi-scope (phase+ delta (shifted-multi-scope-phase sms))
                                (shifted-multi-scope-multi-scope sms))]))

;; Since we tend to shift rarely and only for whole modules, it's
;; probably not worth making this lazy
(define (syntax-shift-phase-level s phase)
  (if (eqv? phase 0)
      s
      (let ()
        (define-memo-lite (shift-all smss)
          (fallback-map
           smss
           (lambda (smss)
             (for*/seteq ([sms (in-set smss)]
                          [new-sms (in-value (shift-multi-scope sms phase))]
                          #:when new-sms)
               new-sms))))
        (syntax-map s
                    (lambda (tail? d) d)
                    (lambda (s d)
                      (struct-copy syntax s
                                   [content* (re-modify-content s d)]
                                   [shifted-multi-scopes
                                    (shift-all (syntax-shifted-multi-scopes s))]))
                    syntax-e))))


;; add each phase where `sms` might possibly have a binding
(define (shifted-multi-scope-add-binding-phases sms phases)
  (define ms (shifted-multi-scope-multi-scope sms))
  (define phase (shifted-multi-scope-phase sms))
  (cond
    [(shifted-to-label-phase? phase)
     (set-add phases #f)]
    [else
     (for/fold ([phases phases])
               ([ph (in-hash-keys (unbox (multi-scope-scopes ms)))])
       (if (label-phase? ph)
           (set-add phases #f)
           (set-add phases (phase- phase ph))))]))

;; ----------------------------------------

;; Scope swapping is used to make top-level compilation relative to
;; the top level. Each top-level environment has a set of scopes that
;; identify the environment; usually, it's a common outside-edge scope
;; and a namespace-specific inside-edge scope, but there can be
;; additional scopes due to `module->namespace` on a module that was
;; expanded multiple times (where each expansion adds scopes).
;; The `src-scopes` and `dest-scopes` arguments are `seteq`s.
(define (syntax-swap-scopes s src-scopes dest-scopes)
  (if (equal? src-scopes dest-scopes)
      s
      (let-values ([(src-smss src-scs) (partition-scopes src-scopes)]
                   [(dest-smss dest-scs) (partition-scopes dest-scopes)])
        (define-memo-lite (swap-scs scs)
          (if (scope-set-subset? src-scs scs)
              (scope-set-union (scope-set-subtract scs src-scs) dest-scs)
              scs))
        (define-memo-lite (swap-smss smss)
          (fallback-update-first
           smss
           (lambda (smss)
             (if (subset? src-smss smss)
                 (set-union (set-subtract smss src-smss) dest-smss)
                 smss))))
        (syntax-map s
                    (lambda (tail? d) d)
                    (lambda (s d)
                      (struct-copy syntax s
                                   [content* (re-modify-content s d)]
                                   [scopes (swap-scs (syntax-scopes s))]
                                   [shifted-multi-scopes
                                    (swap-smss (syntax-shifted-multi-scopes s))]))
                    syntax-e))))

;; Splits a `seteq` of scopes into a `seteq` of shifted multi-scopes
;; and a scope set of the other scopes
(define (partition-scopes scopes)
  (for/fold ([smss (seteq)] [scs empty-scope-set]) ([sc (in-set scopes)])
    (define g-sc (generalize-scope sc))
    (if (shifted-multi-scope? g-sc)
        (values (set-add smss g-sc) scs)
        (values smss (scope-set-add scs g-sc)))))

;; ----------------------------------------

;; Assemble the complete set of scopes at a given phase by extracting
;; a phase-specific representative from each multi-scope.
(define (syntax-scope-set s phase)
  (scope-set-at-fallback s (fallback-first (syntax-shifted-multi-scopes s)) phase))

(define (scope-set-at-fallback s smss phase)
  (for/fold ([scopes (syntax-scopes s)]) ([rep (in-list (representatives-at-phase smss phase))])
    (scope-set-add scopes rep)))

(define (find-max-scope scopes)
  (when (scope-set-empty? scopes)
    (error "cannot bind in empty scope set"))
  (scope-set-max scopes))

(define (add-binding-in-scopes! scopes sym binding #:just-for-nominal? [just-for-nominal? #f])
  (define max-sc (find-max-scope scopes))
  (define bt (binding-table-add (scope-binding-table max-sc) scopes sym binding just-for-nominal?))
  (set-scope-binding-table! max-sc bt)
  (clear-resolve-cache! sym))

(define (add-bulk-binding-in-scopes! scopes bulk-binding
                                     #:shadow-except [shadow-except #f])
  (define max-sc (find-max-scope scopes))
  (define bt (binding-table-add-bulk (scope-binding-table max-sc) scopes bulk-binding
                                     #:shadow-except shadow-except))
  (set-scope-binding-table! max-sc bt)
  (clear-resolve-cache!))

(define (syntax-any-scopes? s)
  (not (scope-set-empty? (syntax-scopes s))))

(define (syntax-any-macro-scopes? s)
  (for/or ([sc (in-scope-set (syntax-scopes s))])
    (eq? (scope-kind sc) 'macro)))

;; ----------------------------------------

;; Result is #f for no binding, `ambiguous-value` for an ambiguous binding,
;; or binding value
(define (resolve s phase
                 #:ambiguous-value [ambiguous-value #f]
                 #:exactly? [exactly? #f]
                 #:get-scopes? [get-scopes? #f] ; gets scope set instead of binding
                 ;; For resolving bulk bindings in `free-identifier=?` chains:
                 #:extra-shifts [extra-shifts null])
  (define sym (syntax-content s))
  (define scs (syntax-scopes s))
  (let fallback-loop ([smss (syntax-shifted-multi-scopes s)])
    (cond
     [(and (not exactly?)
           (not get-scopes?)
           (resolve-cache-get sym phase scs (fallback-first smss)))
      => (lambda (b)
           (cond
             [(eq? b '#:none)
              (if (fallback? smss)
                  (fallback-loop (fallback-rest smss))
                  #f)]
             [else b]))]
     [else
      ;; The identifier's full scope set at `phase` is `scs` plus the
      ;; phase-specific representatives of its multi-scopes, `reps`. We
      ;; check candidate bindings against that union without building it.
      (define reps (representatives-at-phase (fallback-first smss) phase))
      ;; Normally empty; non-empty only for an identifier with a phaseless multi-scope
      (define pl-reps (phaseless-representatives (fallback-first smss)))
      ;; As we look through all scopes, if we find two where neither
      ;; is a subset of the other, accumulate them into a list; maybe
      ;; we find a superset of both, later; if we end with a list,
      ;; then the binding is ambiguous. We expect that creating a list
      ;; of ambiguous scopes is rare relative to eventual success.
      (define-syntax-rule (candidates sc-seq init-scopes init-binding)
        (for*/fold ([best-scopes init-scopes] [best-binding init-binding])
                   ([sc sc-seq]
                    [(raw-b-scopes binding) (in-binding-table sym (scope-binding-table sc) s extra-shifts)]
                    [b-scopes (in-value (if (null? pl-reps)
                                            raw-b-scopes
                                            (phaseless-normalize-scopes raw-b-scopes pl-reps)))]
                    #:when (and b-scopes binding (scope-set-subset-of-union? b-scopes scs reps)))
          (cond
           [(pair? best-scopes)
            ;; We have a list of scopes where none is a superset of the others
            (cond
             [(for/and ([amb-scopes (in-list best-scopes)])
                (scope-set-subset? amb-scopes b-scopes))
              ;; Found a superset of all
              (values b-scopes binding)]
             [else
              ;; Accumulate another ambiguous set
              (values (cons b-scopes best-scopes) #f)])]
           [(not best-scopes)
            (values b-scopes binding)]
           [(scope-set-subset? b-scopes best-scopes) ; can be `scope-set=?` if binding is overridden
            (values best-scopes best-binding)]
           [(scope-set-subset? best-scopes b-scopes)
            (values b-scopes binding)]
           [else
            ;; Switch to ambiguous mode
            (values (list best-scopes b-scopes) #f)])))
      (define-values (best-scopes0 best-binding0)
        (candidates (in-scope-set scs) #f #f))
      (define-values (best-scopes1 best-binding1)
        (candidates (in-list reps) best-scopes0 best-binding0))
      (define-values (best-scopes best-binding)
        (if (null? pl-reps)
            (values best-scopes1 best-binding1)
            (candidates (in-list pl-reps) best-scopes1 best-binding1)))
      (cond
       [(pair? best-scopes) ; => ambiguous
        (if (fallback? smss)
            (fallback-loop (fallback-rest smss))
            ambiguous-value)]
       [best-scopes
        (resolve-cache-set! sym phase scs (fallback-first smss) best-binding)
        (and (or (not exactly?)
                 (eqv? (+ (scope-set-count scs) (length reps))
                       (scope-set-count best-scopes)))
             (if get-scopes?
                 best-scopes
                 best-binding))]
       [else
        (resolve-cache-set! sym phase scs (fallback-first smss) '#:none)
        (if (fallback? smss)
            (fallback-loop (fallback-rest smss))
            #f)])])))

;; Phase-specific representatives of the multi-scopes in `smss`, which
;; are never in a syntax object's own scope set. Two shifted multi-scopes
;; can have the same representative, and callers rely on a result
;; without duplicates.
(define (representatives-at-phase smss phase)
  (for/fold ([reps null]) ([sms (in-set smss)]
                           #:when (or (label-phase? phase)
                                      (not (shifted-to-label-phase? (shifted-multi-scope-phase sms)))))
    (define ms (shifted-multi-scope-multi-scope sms))
    (define rep (if (multi-scope-phaseless ms)
                    (multi-scope-canonical-representative ms)
                    (multi-scope-to-scope-at-phase ms
                                                   (let ([ph (shifted-multi-scope-phase sms)])
                                                     (if (shifted-to-label-phase? ph)
                                                         (shifted-to-label-phase-from ph)
                                                         (phase- ph phase))))))
    (if (memq rep reps)
        reps
        (cons rep reps))))

(define (bound-identifier=? a b phase)
  (and (eq? (syntax-e a)
            (syntax-e b))
       (scope-set=? (syntax-scope-set a phase)
                    (syntax-scope-set b phase))))
