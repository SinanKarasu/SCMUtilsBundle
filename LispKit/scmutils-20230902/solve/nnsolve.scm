                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

               

                                            
                                        

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    
  

;;;; Simple catch-as-catch-can solver #42.  
;;;  By GJS, November 2003.  For use with SCMUTILS.
;;;  Updated by GJS, 7 April 2008.
;;;  Updated by GJS, 8 April 2009, with suggestions by AXCH.
;;;  Improved by GJS, 16 December 2009.
;;;  Improved by GJS, 10 April 2014: if progress, hopeless->residual.
;;;  New version by GJS 26 Nov 2016: improved, added quadratic
;;;  New version by GJS December 2017: root premises

;; [scmutils-lispkit] stripped MIT declare form

;;; Must be loaded before handler.scm if used in constraint propagator.
;;; Assumes standardized equations, as produced below.

  
                                       

                                                    

                                                    

                                                                   

                                          
                                          
                                     
                                       

                                                         

                                          
                                            
                                                

                                              

                                      
                                          

                                                                   
      

                                   

                   
                                               
                                           
                                         
                                  
                        
                                            
                   
                                  
                                           
            
                                                 
                                
                                                 
                                      
                                        
                   
  

(define (make-solution resid-eqs resid-vars substs tough)
  (list resid-eqs resid-vars substs tough))

(define (residual-equations solution) (car solution))
(define (residual-variables solution) (cadr solution))
(define (substitutions solution) (caddr solution))
(define (tough-equations solution) (cadddr solution))


(define *outstanding-contradictions* #f)

(define-optionals* (solve-incremental equations variables (succeed scmutils:default-object) (fail scmutils:default-object))
  (define *solver-state* #f)
  (define (default-succeed result fail)
    result)
  (define (default-fail)
    (if (null? *outstanding-contradictions*)
        `(failed ,@*solver-state*)
        `(contradictions ,@*outstanding-contradictions*)))
  (if (default-object? fail) (set! fail default-fail))
  (if (default-object? succeed) (set! succeed default-succeed))
  (set! *outstanding-contradictions* '())

  (let lp ((residual-eqs equations)
	   (residual-vars     variables)
	   (substitutions     '())
	   (tough-eqns '())
	   (progress #f)
	   (fail fail))
  
    (define (current-solution)
      (let ((solver-state
             (make-solution
              residual-eqs residual-vars substitutions tough-eqns)))
        (set! *solver-state* solver-state)
        solver-state))

    (define (win)
      (succeed (current-solution) fail))

;;; Continued on next page

;;; Continued

    (cond ((null? residual-vars)
	   (cond ((correct-substitutions? equations substitutions)
		  (win))
		 ((and (not (any contradictory-equation? residual-eqs))
		       (not (any contradictory-equation? tough-eqns)))
		  (win))
		 (else (fail))))
	  ((null? residual-eqs)
	   (cond ((null? tough-eqns)
		  (if (correct-substitutions? equations substitutions)
		      (win)
                      (fail)))
		 (progress
		  (lp (append residual-eqs tough-eqns)
		      residual-vars
		      substitutions
		      '()
		      #f fail))
		 (else (fail))))
	  (else
	   (let ((eqs (sort residual-eqs less-difficult?)))
	     (let ((eqn (car eqs)))
	       (let ((vars
		      (lset-intersection simple:equal?
			 residual-vars (equation-variables eqn))))
		 (if (null? vars)       ; contradiction!
		     (contradiction-failure (list eqn) fail)
		     (let ((var (car (sort vars (lower-order? eqn)))))
		       (isolate-var var eqn
			 (lambda (new-substitution fail)	
			   (use-new-substitution
			    new-substitution
			    (delete eqn residual-eqs simple:equal?)
			    substitutions
			    tough-eqns
			    (lambda (new-residuals
                                     new-substitutions
                                     new-tough
                                     fail)
			      (lp new-residuals
				  (delete var residual-vars simple:equal?)
				  new-substitutions
				  new-tough
				  #t fail))
			    fail))
			 (lambda ()     ; eqn too hard now
			   (lp (delete eqn residual-eqs simple:equal?)
			       residual-vars
			       substitutions
			       (cons eqn tough-eqns)
			       progress fail))))))))))))

(define (correct-substitutions? equations substitutions)
  (every (lambda (equation)
           (let ((expr
                  (equation-expression
                   (apply-substitutions-to-equation equation
                                                    substitutions))))
             (and (number? expr) (~0? expr))))
         equations))

(define (contradiction-failure contradictions fail)
  (fluid-let ((*outstanding-contradictions*
               (append contradictions *outstanding-contradictions*)))
    (fail)))

(define (use-new-substitution newsubst oldresids oldsubsts oldtough
                              succeed fail)
  (let ((new-substitutions
	 (cons newsubst (next-substitutions newsubst oldsubsts)))
	(new-equations
	 (flush-tautologies (next-equations newsubst oldresids)))
	(new-tough
	 (flush-tautologies (next-equations newsubst oldtough))))
    (let ((contradictions
	   (append (filter contradictory-equation? new-equations)
		   (filter contradictory-equation? new-tough))))
      (cond ((null? contradictions)
	     (succeed new-equations new-substitutions new-tough fail))
	    (else
	     (contradiction-failure contradictions fail))))))

(define (contradictory-equation? eqn)
  (let ((expr (equation-expression eqn)))
    (and (number? expr) (not (~0? expr)))))

(define (flush-tautologies equations)
  (filter (lambda (eqn) 
	    (let ((expr (equation-expression eqn)))
	      (not (and (number? expr) (~0? expr)))))
	  equations))

(define (next-equations new-substitution old-equations)
  (let ((new-justs (substitution-justifications new-substitution)))
    (map (lambda (old-equation)
           (backsubstitute-equation new-substitution old-equation))
         (filter (lambda (old-equation)
                   (allowed-substitution? new-justs
                    (equation-justifications old-equation)))
                 old-equations))))

(define (next-substitutions new-substitution old-substitutions)
  (let ((new-justs (substitution-justifications new-substitution)))
    (map (lambda (old-substitution)
           (backsubstitute-substitution new-substitution 
                                        old-substitution))
         (filter (lambda (old-substitution)
                   (allowed-substitution? new-justs
                    (substitution-justifications old-substitution)))
                 old-substitutions))))

(define (allowed-substitution? substitution-justs template-justs)
  (not (any (lambda (premise)
                (and (root-premise? premise)
                     (member (root-premise-opposite premise)
                             template-justs
                             simple:equal?)))
              substitution-justs)))    

(define (isolate-var var eqn succeed fail)
  ;; succeed = (lambda (new-substitution) ...)
  ;; fail    = (lambda () ...)
  (isolatable? var (equation-expression eqn)
    (lambda (value fail . root-premises)
      ;; If there are multiple roots, we get root premises supporting
      ;; the choice of root.  Seq quadratic-formula, below.
      (let ((justs (equation-justifications eqn)))
        ;;(pp `(isolate ,eqn ,value ,root-premises ,justs))
        (if (any (lambda (root-premise)
                   (member (root-premise-opposite root-premise)
                           justs
                           simple:equal?))
                 root-premises)
            (error "This should not happen--ISOLATE-VAR") ;(fail)
            (succeed
             (make-substitution var value
                                (just-union root-premises justs))
             fail))))
    fail))
	
(define (isolatable? var expr succeed fail)
  (let lp ((expr expr) (fail fail))
    ;; expr is residual asserted to be zero 
    (cond ((simple:equal? var expr)
           (succeed 0 fail))
          ((positive-power? expr)
	   (lp (car (operands expr)) fail))
          ((product? expr)
           (let flp ((factors (operands expr)))
             (if (pair? factors)
                 (let ((ff (car factors)))
                   (lp ff
                       (lambda () (flp (cdr factors)))))
                 (fail))))
          ((quotient? expr)             ;numerator
           (lp (car (operands expr)) fail))
          ((sum? expr)
           (fpf-analyze expr
             (lambda (analyzed kernel-map)
               (if (occurs? var kernel-map)
                   (if (occurs? var analyzed)
                       (fail)
                       (kernel-subproblem var analyzed kernel-map
                                          succeed fail))
                   (algebra-problem var analyzed succeed fail)))))
          (else (fail)))))

(define (fpf-analyze expr cont)
  ;; cont = (lambda (analyzed kernel-map) ...)
  ((initializer fpf:analyzer))
  (let ((analysis
         ((expression-analyzer fpf:analyzer)
          expr)))
    (cont analysis
          ((auxiliary-variable-fetcher fpf:analyzer)))))

(define (algebra-problem var analyzed succeed fail)
  (collect-terms var analyzed
                 (lambda (c b a high)
                   (cond ((not (g:zero? high)) (fail))
                         ((not (g:zero? a)) ;a*x^2+b*x+c=0
                          (quadratic-formula a b c
                                             succeed fail))
                         ((not (g:zero? b)) ;b*x+c=0
                          (linear-formula b c
                                          succeed fail))
                         ((not (g:zero? c))
                          ;;(error "Contradiction")
                          (fail))))))

(define (kernel-subproblem var analyzed kernel-map succeed fail)
  (let ((kernels (map car kernel-map))
        (top-level-kspecs 
         (filter (lambda (kentry) (occurs? (car kentry) analyzed)) kernel-map)))
    (cond ((null? top-level-kspecs) (error "Non-kernel residue" analyzed) #f)
          ((null? (cdr top-level-kspecs))
           ;; I can handle only one kernel in a residue
           (let* ((kspec (car top-level-kspecs))
		  (kvar (car kspec)) (kexp (cadr kspec))
		  (koperator (operator kexp)) (krands (operands kexp)))
	     (let ((karg (car krands)) 
		   (opspec (kernel-operator-spec koperator))) ;invertible?
	       ;; solve for kernel var and invert kernel operator
	       ;; to get kargval, the value for karg
	       (if opspec      
		   (if (not (null? (cdr krands))) ;only 1arg kernel operators
		       (fail)
		       (isolatable? kvar analyzed
		         (lambda (kvar-value fail)
                           (let* ((kargval ((kernel-invert opspec) kvar-value))
                                  (to-solve (s:simplify (symb:- karg kargval))))
                             (if (any (lambda (kernel) (occurs? kernel karg)) kernels)
                                 (kernel-subproblem var to-solve kernel-map succeed fail)
                                 (isolatable? var to-solve succeed fail))))
                         fail))
		   (isolatable? var (s:simplify (substitute kexp kvar analyzed))
                                succeed fail)))))
	  (else (fail)))))

(define (kernel-operator-spec op)
  (assoc op *kernel-operator-table* simple:equal?))

(define *kernel-operator-table*
  `( (sqrt ,symb:square)
     (exp ,symb:log) (log ,symb:exp)
     (sin ,symb:asin) (asin ,symb:sin)
     (cos ,symb:acos) (acos ,symb:cos)
     (tan ,symb:atan) (atan ,symb:tan) ))

(define (kernel-invert opspec)
  (cadr opspec))

(define (collect-terms var analyzed cont)
  ;; Assumes fpf. finds coefficients of powers of var in order:
  ;; cont = (lambda (constant linear quadratic higher) ...)
  (assert (sum? analyzed))
  (let ((terms (operands analyzed)))
    (assert (not (null? terms)))
    (let lp ((terms terms) (const 0) (lin 0) (quad 0) (high 0))
      (define (assimilate-expt t coeff)
        (let ((exponent (cadr (operands t))))
          (if (number? exponent)
              (cond ((= exponent 2)
                     (lp (cdr terms)
                         const
                         lin
                         (symb:sum coeff quad)
                         high))
		    (else
		     (lp (cdr terms)
			 const
			 lin
			 quad
			 (symb:sum coeff high))))
              (lp (cdr terms)
                  const
                  lin
                  quad
                  (symb:sum coeff high)))))
      (if (null? terms)
          (cont (s:simplify const)
                (s:simplify lin)
                (s:simplify quad)
                (s:simplify high))
          (let ((t (car terms)))
            (if (occurs? var t)
                (cond ((simple:equal? var t)
                       (lp (cdr terms) const (symb:sum 1 lin) quad high))
                      ((expt? t)
                       (assimilate-expt t 1))
                      ((product? t)
                       (let ((f
                              (find (lambda (factor) (occurs? var factor))
                                    (operands t))))
                         (let ((others (delete f t simple:equal?)))
                           (cond ((simple:equal? var f)
                                  (lp (cdr terms)
                                      const
                                      (symb:sum others lin)
                                      quad
                                      high))
                                 ((expt? f)
                                  (assimilate-expt f others))
                                 (else (error "not in fpf"))))))
                      (else (error "not in fpf")))
                (lp (cdr terms)
                    (symb:sum t const) lin quad high)))))))

(define (positive-power? expr)
  (and (expt? expr)
       (number? (cadr (operands expr)))
       (> (cadr (operands expr)) 0)))

(define (linear-formula m b succeed fail)
  (succeed (symb:quo (symb:negate b) m)
           fail))

;;; There may be two roots to a quadratic!  So we need to have
;;; hypothetical premises for each choice.

  
                                     
             
                                                  
                                                     
                                              
                                              
                                         
                                          
          
  

(define (make-root-premise-pair equation-name)
  (let ((+premise-name (cons '+ equation-name))
        (-premise-name (cons '- equation-name)))
    (let ((+premise (make-root-premise +premise-name))
          (-premise (make-root-premise -premise-name)))
      (eq-put! +premise 'opposite -premise)
      (eq-put! -premise 'opposite +premise)
      (eq-put! +premise 'root-premise #t)
      (eq-put! -premise 'root-premise #t)
      (list +premise -premise))))
         
(define-structure hypothetical name extra)

  
                                    
                                         

                                    
                                            

                                                                

                                       
  

(define hypothetical-memory (make-hash-table))

(define (make-root-premise premise-name)
  ;; Assumes name is a list of elts by eqv?
  (hash-table-intern! hypothetical-memory
                      premise-name
                      (lambda ()
                        (make-hypothetical premise-name #f))))

(define (hash-table-intern! table key get-value)
  (or (hash-table-ref/default table key #f)
      (let ((value (get-value)))
        (hash-table-set! table key value)
        value)))

(define (root-premise? thing)
  (eq-get thing 'root-premise))

(define (root-premise-opposite root-premise)
  (eq-get root-premise 'opposite))

(define (quadratic-formula a b c succeed fail)
  (define (two-roots r1 r2)
    (let ((hyps
           (make-root-premise-pair
            (list 'quadratic a b c))))
      ;;The extra arg to succeed is a root premise
      ;; see isolate-var, above.
      (succeed r1     
               (lambda ()
                 (succeed r2 fail (cadr hyps)))
               (car hyps))))
  (define (quadratic-symbolic a b c)
    (let ((sd
           (symb:sqrt
            (symb:difference (symb:square b)
                             (symb:product 4 a c))))
          (-b (symb:difference b))
          (|2a| (symb:product 2 a)))
      (two-roots
       (symb:quotient (symb:sum -b sd) |2a|)
       (symb:quotient (symb:difference -b sd) |2a|))))
  ;;(cpp `(a= ,a  b= ,b  c= ,c))
  (if (and (number? a) (number? b) (number? c))
      (quadratic a b c  ;from src/kernel/numeric.scm
                 two-roots              ;real
                 two-roots              ;complex
                 (lambda (r)            ;double
                   (succeed r fail))
                 fail                   ;linear
                 fail)                  ;no solution
      (quadratic-symbolic a b c)))

(define (backsubstitute-substitution new-substitution substitution)
  (if (occurs? (substitution-variable new-substitution)
	       (substitution-expression substitution))
      (make-substitution
       (substitution-variable substitution)
       (substitute (substitution-expression new-substitution)
		   (substitution-variable new-substitution)
		   (substitution-expression substitution))
       (just-union (substitution-justifications new-substitution)
		   (substitution-justifications substitution)))
      substitution))

(define (backsubstitute-equation substitution equation)
  (if (occurs? (substitution-variable substitution)
	       (equation-expression equation))
      (make-equation
       (substitute (substitution-expression substitution)
		   (substitution-variable substitution)
		   (equation-expression equation))
       (just-union (substitution-justifications substitution)
		   (equation-justifications equation)))
      equation))

(define (substs->equations substs)
  (map subst->equation substs))

(define (subst->equation subst)
  (make-equation
   (symb:- (substitution-variable subst)
	   (substitution-expression subst))
   (substitution-justifications subst)))

(define (apply-substitutions expression substitutions)
  (let loop ((expression expression)
	     (substs substitutions)
	     (justs '()))
    (cond  ((null? substs) (cons expression justs))
	   ((occurs? (substitution-variable (car substs)) expression)
	    (loop (s:simplify
		   (substitute (substitution-expression (car substs))
			       (substitution-variable (car substs))
			       expression))
		  (cdr substs)
		  (just-union (substitution-justifications (car substs))
			      justs)))
	   (else (loop expression (cdr substs) justs)))))

(define (apply-substitutions-to-equation equation substitutions)
  (let ((result
	 (apply-substitutions (equation-expression equation)
			      substitutions)))
    (let ((expression (car result)) (justs (cdr result)))
      (make-equation expression         ;not just-union; already done.
	(lset-union simple:equal? (equation-justifications equation) justs)))))

(define (make-substitution var value justs)
  (if (any (lambda (just)
             (and (root-premise? just)
                  (member (root-premise-opposite just)
                          justs
                          simple:equal?)))
           justs)
      (begin (error "Aargh-subst") #f))
  (list (list '= var (s:simplify value)) justs))

(define (substitution-variable subst) (cadar subst))
(define (substitution-expression subst) (caddar subst))
(define (substitution-justifications subst) (cadr subst))


(define (make-equation expr justs)
  (let* ((specs (standardize-equation expr '() '() #f))
	 (pexpr (car specs))
	 (vspecs (cadr specs)))
    (if (any (lambda (just)
             (and (root-premise? just)
                  (member (root-premise-opposite just)
                          justs
                          simple:equal?)))
           justs)
      (begin (error "Aargh-eqn") #f))
    (list pexpr justs vspecs)))

(define (equation-expression eqn) (car eqn))
(define (equation-justifications eqn) (cadr eqn))
(define (equation-variables eqn) (caddr eqn))

(define s:simplify g:simplify)

(define (occurs? var expr)
  (or (simple:equal? var expr)
      (and (pair? expr)
	   (or (occurs? var (car expr))
	       (occurs? var (cdr expr))))))

(define variable-present? (lambda (var) (lambda (eqn)
  (member var (equation-variables eqn) simple:equal?))))

(define (fewer-variables? eqn1 eqn2)
  (< (length (equation-variables eqn1))
     (length (equation-variables eqn2))))

(define (equation-difficulty equation)
  (apply +
         (map (max-exponent (equation-expression equation))
              (equation-variables equation))))

(define max-exponent (lambda (expression) (lambda (var)
  (let lp ((expr expression))
    (cond ((null? expr) 0)
	  ((simple:equal? expr var) 1)
	  ((expt? expr)
	   (if (simple:equal? (car (operands expr)) var)
	       (cadr (operands expr))
	       0))
	  ((list? expr) (apply max (map lp expr)))
	  (else 0))))))

(define (less-difficult? eqn1 eqn2)
  (< (equation-difficulty eqn1) (equation-difficulty eqn2)))

(define (lower-order? eqn)
  (let ((me (max-exponent (equation-expression eqn))))
    (lambda (v1 v2)
      (< (me v1) (me v2)))))


(define (just-union j1s j2s)
  (lset-union simple:equal? j1s j2s))

  
                            
                                          
                                        
                                             
                                              
                                                  
  

;;; A contradiction is an equation where the expression 
;;; cannot be zero.

(define (make-contradiction expr justs vars)
  (list expr justs vars))

(define (contradiction-expression c)
  (car c))

(define (contradiction-justifications c)
  (cadr c))

(define (contradiction-variables c)
  (caddr c))

;;; This stuff is in support of standardize-equation, below.

(define *zero-threshold* 1e-15)		;for small numbers

(define (differential-operator? expression)
  (or (D? expression) (Dn? expression)))

(define (D? x)
  (and (pair? x)
       (eq? (car x) 'D)))

(define (D2? x)
  (and (pair? x) 
       (simple:equal? (car x) '(expt D 2))))

(define (Dn? x)
  (and (pair? x) 
       (expt? (car x))
       (eq? (car (operands (car x))) 'D)))


;;; The procedure standardize-equation is a wierd device that performs
;;; several functions.  It walks the residual, finding the variables
;;; that one might want to solve for and adds them to the given
;;; variables.  This is the new-map.  Given an independent variable,
;;; say t, it finds expression that are functions of t, such as (f t),
;;; ((D f) t), (((expt D 2) f) t) and adds them to the given functions
;;; and the map.  This is useful for hacking differential equations,
;;; by extracting the time functions from the algebraic skeleton.

;;; This code also finds very small numbers and makes them zero, to
;;; improve simplification -- this is questionable.

  
                  
                                              
                                
          
                       
                 
                 
                           
                     
                   
                
                              
                                                 
                            
  

(define-optionals* (standardize-equation residual variables functions variable (continue scmutils:default-object))
  ;; returns list = (new-residual new-map functions)
  (let ((redo #f))	; True if an inexact number becomes exact
    (define (walk-expression expression map functions continue)
      (cond ((pair? expression)
	     (let ((rator (operator expression))
		   (rands (operands expression)))
	       (cond ((and (= (length rands) 1) (eq? (car rands) variable))
		      (continue expression
				(list-adjoin expression map)
				(list-adjoin rator functions)))
		     ((differential-operator? expression)
		      (continue expression
				map
				(list-adjoin expression functions)))
		     (else
		      (walk-expression rator map functions
			(lambda (rator-result rator-map rator-functions)
			  (walk-list rands rator-map rator-functions
			     (lambda (rands-result rands-map rands-functions)
			       (continue (cons rator-result rands-result)
					 rands-map
					 rands-functions)))))))))
	    ((number? expression)
	     (continue (if (and (inexact? expression)
				(< (magnitude expression) *zero-threshold*))
			   (begin (set! redo #t) 0)
			   expression)
		       map
		       functions))
	    ((memq expression '(+ - / * D expt sqrt exp log sin cos))
	     (continue expression map functions))
	    (else
	     (continue expression (list-adjoin expression map) functions))))
    (define (walk-list elist map functions continue)
      (if (pair? elist)
	  (walk-expression (car elist) map functions
	    (lambda (car-result car-map car-functions)
	      (walk-list (cdr elist) car-map car-functions 
			 (lambda (cdr-result cdr-map cdr-functions)
			   (continue (cons car-result cdr-result)
				     cdr-map
				     cdr-functions)))))
	  (continue elist map functions)))
    (let lp ((residual (s:simplify residual)))
      (walk-expression (if (quotient? residual)
			   (symb:dividend residual)
			   residual)
		       variables
		       functions
		       (lambda (expression map funs)
			 (if redo
			     (begin (set! redo #f)
				    (lp (s:simplify expression)))
			     ((if (default-object? continue)
                                  list
                                  continue)
                              expression map funs)))))))

  
                    

                       
                                                             
                                                       
              
  
                                            
  

                       
                                                         
                                                  
                                                   
                
  
                                                              
  

                       
                                                         
                                                  
                                                   
                
  
                                                              
  

                                                        

                       
                                                             
                                                       
              
  
                                           
  

                                                  

                       
                                                      
                                               
                                                                      
                
  
                                                               
  

                                           

                       
                                                                 
                                               
                
  
                                                                    
  

                       
                                                                 
                                               
                
  
                                                                 
  

                                      

                       
                                                                 
                                               
                
  
   
    
                                                                
                      
    
  

                                                           

                       
                                                                                 
                                                      
                                                       
                
  
                                                                 
  

                       
                                                                                 
                                                      
                                                       
                
  
                                                                 
  

                       
                                                                                 
                                                      
                                                       
                
  
                                                                 
  

                       
                                                                                 
                                                      
                                                       
                
  
                                                                 
  

                       
                                                                                 
                                                      
                                                       
                
  
                                                                 
  

                       
                                                                                 
                                                      
                                                       
                
  
                                                                 
  

                        

                       
                                                                             
                                                           
                
  
                                                  
  

                       
                                                                
                                                                   
                
  
                                                  
  
                                                                    
                                                 

                                                                        
                       
                                                                
                                                                   
              
                                          
                         

  
   
   
                                                          
                                                           
    
  
  
   
   
                                                        
                                                         
    
  
  
   
   
                                                          
                                                           
    
  
  
   
   
                                                        
                                                         
    
  
  
   
   
                                                          
                                                           
    
  
  
   
   
                                                        
                                                         
    
  
  
    
  


                                                                 
                       
                                                        
                                         
            
  
                          
  

                       
                                                        
                                          
            
  
                           
  
                                                                       

                       
                                                                 
                                                
                                              
              
  
                                            
  

                       
                                                                 
                                                
                                              
              
  
               
                                                    
                                                     
                                                   
                                                    
    
                                        
                                        
                                        
                                                                           
     
    
                                        
                                        
                                        
                                                                           
     
                                                   
                                                   
    
                                        
                                        
                                        
                                                                           
     
    
                                        
                                        
                                        
                                                                           
     
                                                    
                                                    
    
                                        
                                        
                                        
                                                                           
     
    
                                        
                                        
                                        
                                                                           
     
                                                   
    
                                        
                                        
                                        
                                                                           
     
    
                                        
                                        
                                        
                                                                           
     
                                                   
    
                                        
                                        
                                        
                                                                           
     
    
                                        
                                        
                                        
                                                                           
     
                                                    
    
                                        
                                        
                                        
                                                                           
     
    
                                        
                                        
                                        
                                                                           
     
                                                     
  
                                                 

                                                       
                       
                                                                 
                                                
                                              
              
  
                                                                    
   
                                                     
                                                    
    
  

                                 
                       
                                                                 
                                                
                                              
                
   
   
   
                                                        
                                                     
                                                    
    
  

                                     

                  
                                                             
     
                      
               
          
                   
  
                                                              
  
  
                                                              
  
          


                  
                                                            
                                                              
     
                      
               
          
                   
  
                                                              
  
  
                                                               
  
          

                  
                                                            
                                                             
       
                      
               
          
                   
  
   
   
                                                         
                                                    
    
  
  
   
   
                                                         
                                                    
    
  
  
   
   
                                                      
                                                    
    
  
  
   
   
                                                      
                                                    
    
  
  
   
   
                                                   
                                                          
    
  
  
   
   
                                                   
                                                       
    
  
          

                                          


                                                           

                       
                                                             
            
                                

                       
                                                                    
            
                                                      
  

  
                                                                             
                 
       
                 
                                                                             
                                                                         
                                                        
              
                 
                                                                           
                                     
              
                 
                                                                           
                                     
              
                 
                                                                              
                                                  
              
                 
                                                                        
                                                                          
                                     
              
                 
                                                                             
                                                          
              
                 
                                                                             
                                                         
              
                 
                                                                             
                                                                              
                                     
              
                 
                                                                         
                                                                            
                                       
              
                 
                                                                          
                                                                          
                                     
              
                 
                                                                            
                                                                               
                                                                               
              
                 

                
                                                                                 

                                                        

              
  
                           
                                                  
                              
                            
                     
                   
                   
                  
                
                 
                            
                     
           
                             
                      
                      
                             
                
                   
           
                      
             
           
                             
                      
                             
                   
           
                      
             
           
                             
                      
                      
                   
                    
                      
             
           
                            
                   
                   
                  
                  
                
                 
                            
                     

           
                          
                      
                             
                   
                   
                   
           
                      
             
           
                             
                             
                   
                   
           
                      
             
           
                             
                      
                   
                   
                    
                      
              
                                                         
  

         
                            
                                              
                                    
              
  
                         
                 
                   
                 
                     
                 
                   
                 
                   
                     
                          
  
  

;;; To make this less painful, 
;;; given a structure of residuals that should be zero.


(define-optionals* (simple-solve struct unknowns (knowns scmutils:default-object) (show-eqns? scmutils:default-object))
  (define (make-equations resids)
    (map (lambda (e n)
	   (make-equation e (list (symbol 'eq: n))))
	 resids
	 (iota (length resids))))
  (define (make-substitutions news olds expression)
    (assert (= (length news) (length olds)))
    (let lp ((n news) (o olds) (expression expression))
      (cond ((null? n) expression)
	    ((simple:equal? (car n) (car o))
	     (lp (cdr n) (cdr o) expression))
	    (else
	     (lp (cdr n)
		 (cdr o)
		 (substitute (car n) (car o) expression))))))
  (let* ((knowns (if (default-object? knowns) '() knowns))
	 (internal-unknowns
	  (map (lambda (unk)
		 (if (symbol? unk)
		     unk
		     (generate-uninterned-symbol 'x)))
	       unknowns))
	 (internal-knowns
	  (map (lambda (kn)
		 (if (symbol? kn)
		     kn
		     (generate-uninterned-symbol 'k)))
	       knowns))
	 (eqns
	  (flush-tautologies
	   (make-equations
	     (map (lambda (resid)
		    (make-substitutions internal-knowns knowns
		      (make-substitutions internal-unknowns unknowns
					  (s:simplify resid))))
		  (s:fringe struct)))))
	 (solns
	  (make-substitutions knowns internal-knowns
	    (make-substitutions unknowns internal-unknowns 
	      (solve-incremental eqns internal-unknowns)))))
    (if (not (or (default-object? show-eqns?)
		 (not show-eqns?)))
	(cpp eqns))
                                            
                    
                                                                         
                                                         
                                           
      
    (cons '*solution* solns)))

  
             
                           
                            
        
  
              
       
                           
                            
         
  

             
                                   
                                    
               
    
    
                                                   
                                             
  
              
       
                               
                                
         
  

             
                                      
                                    
               
         
    
                                               
                                              
  
              
       
                                                     
                                                     
        
  
  
