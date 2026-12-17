#lang racket/base
(require racket/file
         racket/system
         racket/path
         compiler/find-exe)

;; Compiled code is deterministic in the sense that compiling the same
;; modules sequentially from the same starting point produces the same
;; bytes. It's not deterministic in a stronger sense: when a module is
;; compiled can affect its compiled form, such as whether its
;; dependencies were compiled in the same process or loaded from
;; compiled form, and what else was loaded before. (Among other
;; reasons, cross-phase persistent instances are shared, so the
;; history of a process can show through.)
;;
;; This test checks the guarantee by compiling twice, each time in a
;; fresh process and with an initially empty compiled-file root, so
;; that everything is compiled from source, and checking that the
;; resulting files are the same.
;;
;; The compilation manager relies on every module that is loaded and
;; used by the modules being compiled to be up to date. Running `raco
;; make` doesn't establish that from scratch, since `raco make` itself
;; loads `racket/base` and more before it installs the compilation
;; manager. So, `driver` does what `raco setup` does to bootstrap: it
;; is written in '#%kernel, it loads the compilation manager from
;; source in a separate namespace, and it installs that compilation
;; manager before loading anything else, so that everything else
;; (including `compiler/cm`) is compiled before it's used.

(define driver
  '(module driver '#%kernel
     (#%require '#%paramz '#%builtin)
     (define-values (make-handler)
       (with-continuation-mark
           parameterization-key
           (extend-parameterization (continuation-mark-set-first #f parameterization-key)
                                    current-namespace (let-values ([(ns) (make-empty-namespace)])
                                                        (namespace-attach-module (current-namespace)
                                                                                 ''#%builtin
                                                                                 ns)
                                                        ns)
                                    use-compiled-file-paths null)
         (dynamic-require 'compiler/private/cm-minimal
                          'make-compilation-manager-load/use-compiled-handler)))
     (current-load/use-compiled (make-handler))
     (let-values ([(managed-compile-zo) (dynamic-require 'compiler/cm 'managed-compile-zo)])
       (for-each (lambda (f) (managed-compile-zo (string->path f)))
                 (vector->list (current-command-line-arguments))))))

(define (compile-into driver-file root files)
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"PLTCOMPILEDROOTS" (path->bytes root))
  (unless (parameterize ([current-environment-variables env])
            (apply system* (find-exe) "-u" driver-file files))
    (error 'deterministic-zo "compilation failed")))

(define (compiled-files root)
  (sort (for/list ([f (in-list (find-files file-exists? root))])
          (find-relative-path root f))
        string<?
        #:key path->string))

(define (check files)
  (define dir (make-temporary-directory "deterministic-zo~a"))
  (define root1 (build-path dir "1"))
  (define root2 (build-path dir "2"))
  (define driver-file (build-path dir "driver.rkt"))
  (call-with-output-file* driver-file
    (lambda (o) (write driver o)))
  (printf "compiling ~a files into ~a\n" (length files) root1)
  (compile-into driver-file root1 files)
  (printf "compiling ~a files into ~a\n" (length files) root2)
  (compile-into driver-file root2 files)
  (define fs1 (compiled-files root1))
  (define fs2 (compiled-files root2))
  (unless (equal? fs1 fs2)
    (error 'deterministic-zo "different sets of compiled files\n  only in first: ~s\n  only in second: ~s\n  kept in: ~a"
           (remove* fs2 fs1)
           (remove* fs1 fs2)
           dir))
  (define diffs
    (for/list ([f (in-list fs1)]
               #:unless (equal? (file->bytes (build-path root1 f))
                                (file->bytes (build-path root2 f))))
      f))
  (unless (null? diffs)
    (error 'deterministic-zo "compiled files differ: ~a\n  kept in: ~a"
           (apply string-append
                  (for/list ([f (in-list diffs)])
                    (format "\n   ~a" f)))
           dir))
  (printf "~a compiled files are the same\n" (length fs1))
  (delete-directory/files dir))

(define collects-dir
  (let-values ([(dir name dir?)
		(split-path
		 (collection-file-path "sc.rkt" "racket/private"))])
    (simplify-path (build-path dir 'up 'up))))

(define (collects-files)
  (for/list ([f (in-list (find-files (lambda (f)
                                       (and (regexp-match? #rx"[.]rkt$" f)
                                            (file-exists? f)))
                                     collects-dir))])
    (path->string f)))

(module+ test
  (check (collects-files))
  (module config info
    (define timeout 600)))

;; Command line: modules to compile, or none to compile all of "collects"
(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (check (if (null? args)
             (collects-files)
             (for/list ([f (in-list args)])
               (path->string (path->complete-path f))))))
