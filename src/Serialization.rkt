#lang racket

;; The textual form of one BST test case, shared by the `solve` runner
;; (its counterexamples), the `test` runner (its `${inputs}`) and the
;; `sample` runner (its values), so a counterexample recorded by one can
;; be replayed by another.  The form is the one of `etna.toml`'s
;; witnesses: `E` for the empty tree, `(T l k v r)` for a node, and one
;; case holding a property's arguments in order — a bare tree for the
;; single-argument properties, a flat list otherwise, e.g.
;; `((T E 2 1 E) 0 2 0)`.

(provide tree->case-string
         args->case-string
         value->case-string
         case->args
         emit-campaign-result)

(require racket/match
         racket/string
         json
         "Impl.rkt")

;; tree A -> string
(define (tree->case-string t)
  (match t
    [(E) "E"]
    [(T l k v r)
     (format "(T ~a ~a ~a ~a)"
             (tree->case-string l)
             (~s k)
             (~s v)
             (tree->case-string r))]))

;; one generated argument (a tree or a number) -> string
(define (arg->case-string a)
  (cond
    [(or (E? a) (T? a)) (tree->case-string a)]
    [(number? a) (format "~s" a)]
    [else (error 'arg->case-string "unsupported case argument: ~s" a)]))

;; The arguments of a property, in order, as one case.
(define (args->case-string args)
  (match args
    [(list arg) (arg->case-string arg)]
    [_ (format "(~a)" (string-join (map arg->case-string args) " "))]))

;; A sampled value: the samplers of "Sampling.rkt" return the argument
;; list for multi-argument properties and the argument itself for
;; single-argument ones.
(define (value->case-string v)
  (if (list? v) (args->case-string v) (args->case-string (list v))))

;; One element of a case s-expression -> a tree or a number.
(define (sexp->arg s)
  (match s
    ['E (E)]
    [(? number?) s]
    [(list 'T l k v r) (T (sexp->arg l) k v (sexp->arg r))]
    [else (error 'sexp->arg "unsupported case element: ~s" s)]))

;; One case s-expression -> the property's arguments, in order.  A
;; single-argument property takes its argument bare, the others take a
;; flat list of them.
(define (case->args arity c)
  (if (= arity 1)
      (list (sexp->arg c))
      (map sexp->arg c)))

;; One campaign-result JSON line on stdout, per etna-cli v0.2.0's
;; campaign-result schema; `counterexample` is present only when a case
;; fails.
(define (emit-campaign-result status tests discarded time-ms [counterexample #f] [status-reason #f])
  (define fields
    `((status . ,(format "~a" status))
      (tests . ,tests)
      (discarded . ,discarded)
      (time . ,(format "~ams" time-ms))))
  (displayln
   (jsexpr->string
    (make-hash
     (append
      (if counterexample `((counterexample . ,counterexample)) '())
      (if status-reason `((status_reason . ,status-reason)) '())
      fields)))))
