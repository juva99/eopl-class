(module interp (lib "eopl.ss" "eopl")
  
  ;; interpreter for the LET language.  The \commentboxes are the
  ;; latex code for inserting the rules into the code in the book.
  ;; These are too complicated to put here, see the text, sorry.

  (require "drscheme-init.scm")

  (require "lang.scm")
  (require "data-structures.scm")
  (require "environments.scm")

  (provide value-of-program value-of)

;;;;;;;;;;;;;;;; the interpreter ;;;;;;;;;;;;;;;;

  ;; value-of-program : Program -> ExpVal
  ;; Page: 71
  (define value-of-program 
    (lambda (pgm)
      (cases program pgm
        (a-program (exp1)
          (value-of exp1 (init-env))))))

  ;; value-of : Exp * Env -> ExpVal
  ;; Page: 71
  (define value-of
    (lambda (exp env)
      (cases expression exp

        ;\commentbox{ (value-of (const-exp \n{}) \r) = \n{}}
        (const-exp (num) (num-val num))

        ;\commentbox{ (value-of (var-exp \x{}) \r) = (apply-env \r \x{})}
        (var-exp (var) (apply-env env var))

        ;\commentbox{\diffspec}
        (diff-exp (exp1 exp2)
          (let ((val1 (value-of exp1 env))
                (val2 (value-of exp2 env)))
            (let ((num1 (expval->num val1))
                  (num2 (expval->num val2)))
              (num-val
                (- num1 num2)))))

        ;\commentbox{\zerotestspec}
        (zero?-exp (exp1)
          (let ((val1 (value-of exp1 env)))
            (let ((num1 (expval->num val1)))
              (if (zero? num1)
                (bool-val #t)
                (bool-val #f)))))
              
        ;\commentbox{\ma{\theifspec}}
        (if-exp (exp1 exp2 exp3)
          (let ((val1 (value-of exp1 env)))
            (if (expval->bool val1)
              (value-of exp2 env)
              (value-of exp3 env))))

        ;\commentbox{\ma{\theletspecsplit}}
        (let-exp (var exp1 body)       
          (let ((val1 (value-of exp1 env)))
            (value-of body
              (extend-env var val1 env))))

        (do-exp (ids inits steps bools results)
          (if (or (null? ids) (null? bools))
            (eopl:error "you must have atleast 1 variable and 1 condition")
            (do-loop ids steps bools results (init-do ids inits env))
            )
          )
        )))

  (define do-loop
    (lambda (ids steps bools results ext-env)
      (let ((idx (check-bools bools 0 ext-env)))
        (if (not (equal? -1 idx))
          (value-of (list-ref results idx) ext-env)
          (do-loop ids steps bools results (update-env ids steps ext-env))
        )
      )
    )
  )

  (define check-bools
    (lambda (bools idx ext-env)
      (if (null? bools)
        -1
        (if (expval->bool (value-of (car bools) ext-env))
          idx
          (check-bools (cdr bools) (+ idx 1) ext-env)
        )
      )
    ))

  (define update-env
    (lambda (ids steps old-env)
      (if (null? ids)
        old-env
        (let (
          (new-vals (map 
              (lambda (id step) 
                (num-val (+ (expval->num (apply-env old-env id)) 
                  (expval->num (value-of step old-env)))))
                  ids steps)))
          (multi-extend ids new-vals old-env)
          ))))

  (define multi-extend
    (lambda (ids vals ext-env)
      (if (null? ids)
        ext-env
        (multi-extend (cdr ids) (cdr vals) (extend-env (car ids) (car vals) ext-env)))
   ))


  (define init-do
    (lambda (ids vals ext-env)
      (if (null? ids)
        ext-env
        (init-do (cdr ids) (cdr vals) (extend-env (car ids) (value-of (car vals) ext-env) ext-env)))
   ))
  )

