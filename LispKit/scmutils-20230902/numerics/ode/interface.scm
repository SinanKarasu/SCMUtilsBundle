                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; State advancer for parametric system derivatives with
;;;    arbitrarily-structured states.

;; [scmutils-lispkit] stripped MIT declare form

;;; Assumptions:
;;;  Integrators never step further than suggested dt.
;;;  System derivatives always have independent variable in slot 0.

  
                  

            
                 
            
                           
                          
                               
                          
                             
                        
                                
                                     
       
  

(define (evolve parametric-sysder . parameters)
  (opt*-lambda (initial-state monitor dt-monitor tfinal (eps scmutils:default-object) (dt scmutils:default-object))
    (let* (;; First float all numeric arguments.
	   (dt-monitor (->flonum dt-monitor))
	   (dt (if (default-object? dt)
		   dt-monitor
		   (->flonum dt)))
	   (eps (cond ((default-object? eps)
		       *default-advancer-tolerance*)
		      ((number? eps) 
		       (->flonum eps))
		      (else eps)))	; may be a custom procedure
	   (tfinal (->flonum tfinal))
	   (parameters (map ->flonum parameters))
	   (initial-state (s:map/r ->flonum initial-state))

	   (direction (sign (- tfinal (s:ref initial-state 0))))
           (dt-monitor (* direction (abs dt-monitor)))
           (dt (* direction (abs dt)))
           (free-run
            (apply free-run-state-advancer parametric-sysder parameters)))
      (define (zero-in state next-state ttarget)
	(let ((current-time (s:ref state 0))
	      (next-time (s:ref next-state 0)))
	  (if (<= (abs (- ttarget current-time)) (abs (- ttarget next-time)))
	      (go-to state ttarget (- ttarget current-time) monitor)
	      (go-to next-state ttarget (- ttarget next-time) monitor))))
      (define (go-to state target-time dt continue)
        (let lp ((state state) (dt dt))
          (if (close-enuf? target-time (s:ref state 0) *time-tolerance*)
              (continue state)
              (let ((time-to-target (- target-time (s:ref state 0))))
                (free-run state
		   (* (sign time-to-target)
                      (min (abs time-to-target) (abs dt)))
                   eps
                   (lambda (new-state dt-obtained dt-suggested)
                     (lp new-state dt-suggested)))))))
      (define (between? t0 t1 t2)
	(<= (* direction t0) (* direction t1) (* direction t2)))
      (monitor initial-state)
      (free-run initial-state dt eps
	 (lambda (new-state dt-obtained dt-suggested)
	   (let loop ((state initial-state)
		      (next-state new-state)
		      (dt-suggested dt-suggested)
		      (tmonitor (+ (s:ref initial-state 0) dt-monitor)))
	     (let ((current-time (s:ref state 0))
		   (next-time (s:ref next-state 0))
		   (dt-suggested (* direction (abs dt-suggested))))
	       (define (do-monitor)
		 (zero-in state next-state tmonitor)
		 (loop state next-state dt-suggested (+ tmonitor dt-monitor)))
	       (if (between? current-time tfinal next-time)
		   (if (between? current-time tmonitor tfinal)
		       (do-monitor)
		       (go-to state tfinal (- tfinal current-time)
                              (lambda (s) (monitor s) s)))
		   (if (between? current-time tmonitor next-time) 
		       (do-monitor)
		       (free-run next-state dt-suggested eps
			  (lambda (new-state dt-obtained dt-suggested)
                            (loop next-state new-state dt-suggested tmonitor))))))))))))

(define *time-tolerance* 1e-13)
(define *default-advancer-tolerance* 1e-12)

  
                                                                   
                                                             
                                         

                             
                 
            
                                                    
          
                     
        
           
           
                                                                       

       
                        

         
                          


                                                                      
                                                                   
                       

                    
                 
            
                           
        
             
       
           
           
                                                                         

        
                          
  

  
                                   
                      

                            
          

                         
            
               
                                      
                                  
                        
                      
      
                                                                        
  

(define (state-advancer sysder . params)
  (let* ((params (map ->flonum params))
	 (free-run (apply free-run-state-advancer sysder params)))
    (opt*-lambda (initial-state dt-required (eps scmutils:default-object) (continue scmutils:default-object))
      (let ((initial-state (s:map/r ->flonum initial-state))
	    (dt-required (->flonum dt-required))
	    (eps (cond ((default-object? eps)
			*default-advancer-tolerance*)
		       ((number? eps) 
			(->flonum eps))
		       (else eps)))
	    (continue
	     (if (default-object? continue)
		 (lambda (new-state dt-obtained dt-suggested) new-state)
		 continue)))
	(define (go-to state target-time dt continue)
	  (let lp ((state state) (dt dt))
	    (if (close-enuf? target-time (s:ref state 0) *time-tolerance*)
		(continue state dt-required dt)
		(let ((time-to-target (- target-time (s:ref state 0))))
		  (free-run state
			    (* (sign time-to-target)
			       (min (abs time-to-target) (abs dt)))
			    eps
			    (lambda (new-state dt-obtained dt-suggested)
			      (lp new-state dt-suggested)))))))
	(let ((tinitial (s:ref initial-state 0))
	      (tfinal (+ (s:ref initial-state 0) dt-required)))
	  (go-to initial-state tfinal (- tfinal tinitial) continue))))))

(define (advance-beyond parametric-sysder . parameters)
  (let ((advancer (apply free-run-state-advancer parametric-sysder parameters)))
    (define (run state dt-suggested eps target-time continue)
      (let lp ((state state) (dt-suggested dt-suggested))
	(if (< (* dt-suggested (s:ref state 0)) (* dt-suggested target-time))
	    (advancer state dt-suggested eps
		      (lambda (new-state dt-obtained dt-suggested)
			(lp new-state dt-suggested)))
	    (continue state dt-suggested dt-suggested))))
    run))

;;; Proceed below this line with caution.  HIC SVNT DRACONES!

(define (free-run-state-advancer parametric-sysder . params)
  (let ((stepper #f))
    (define (flatten state)
      (list->vector (ultra-flatten state)))
    (define (unflatten state fstate)
      (ultra-unflatten state (vector->list fstate)))
    (define (advance-state state dt eps continue)
      ;; Continue = (lambda (new-state dt-obtained dt-suggested) ...)
      (let* ((fstate (flatten state))
	     (n (vector-length fstate)))
	((or stepper
	     (let ((parametric-flat-sysder
                    (make-parametric-flat-sysder parametric-sysder
                      (lambda (params)
                        (lambda (fstate)
                          (flatten ((apply parametric-sysder params)
                                    (unflatten state fstate)))))
                                                 params
                                                 fstate)))
               (set! stepper
                     (ode-advancer (parametric-flat-sysder params)
                                   eps
                                   n))
               stepper))
	 fstate
	 dt
	 (lambda (new-fstate dt-obtained dt-suggested)
	   (continue (unflatten state new-fstate) dt-obtained dt-suggested)))))
    advance-state))

(define (make-parametric-flat-sysder
	 parametric-sysder parametric-flat-sysder params fstate)
  (cond ((gear? *ode-integration-method*)
	 ;; produce f&df
	 (if *compiling-sysder?
	     (let* ((cpfs
		     (compile-parametric-memoized parametric-sysder	    
						  parametric-flat-sysder 
						  params
						  fstate))
		    (parametric-flat-jacobian
		     (lambda (params)
		       (lambda (fstate)
			 (s->m (compatible-shape fstate)
			       ((g:derivative (parametric-flat-sysder params))
				fstate)
			       fstate))))
		    (cpfj
		     (compile-parametric-memoized cpfs
						  parametric-flat-jacobian 
						  params
						  fstate)))
	       
	       (lambda (params)
		 (let ((f (cpfs params)) (df (cpfj params)))
		   (lambda (fstate cont)
		     (cont (f fstate) (df fstate))))))
	     (let ((cs (compatible-shape fstate)))
	       (lambda (params)
		 (let ((f (parametric-flat-sysder params))
		       (df (g:derivative (parametric-flat-sysder params))))
		   (lambda (fstate cont)
		     (cont (f fstate) (s->m cs (df fstate) fstate))))))))
	(*compiling-sysder?
	 ;; produce compiled flat sysder
	 (compile-parametric-memoized
	  parametric-sysder		;for memoizer
	  parametric-flat-sysder	;to be compiled
	  params
	  fstate))
	(else
	 parametric-flat-sysder)))

(define *compiling-sysder? #t)
(define *max-compiled-sysder-table-size* 3)
(define *compiled-sysder-table-size* 0)
(define *compiled-sysder-table* '())

;;; For debugging, set *memoizing-sysder* to #f 
;;; so code will be recompiled.
(define *memoizing-sysder* #t)

(define compile-parametric-memoized
  (let ((sm1 (fix:- *max-compiled-sysder-table-size* 1)))
    (define (run parametric-sysder parametric-flat-sysder params fstate)
      (let* ((n-params (length params))
	     (n-state (vector-length fstate))
	     (x (list n-params n-state parametric-sysder))
	     (seen (assoc x *compiled-sysder-table* simple:equal?)))
	(if (and *memoizing-sysder* seen)
	    (cadr seen)
	    (let ((ans (compile-parametric n-params n-state parametric-flat-sysder)))
	      (cond ((fix:= *compiled-sysder-table-size*
			    *max-compiled-sysder-table-size*)
		     (set! *compiled-sysder-table*
			   (cons (list x ans)
				 (list-head *compiled-sysder-table* sm1))))
		    (else
		     (set! *compiled-sysder-table*
			   (cons (list x ans) *compiled-sysder-table*))
		     (set! *compiled-sysder-table-size*
			   (fix:+ *compiled-sysder-table-size* 1))))
	      ans))))
    run))

;;; For compiling a parametric function of a vector.  
;;; The procedure is of the form (lambda (p1 ... pn) (lambda (v) ...)) 
;;;   The number of parameters is n-params.
;;;   The length of the vector v is n-state-vars.
;;; Makes a compiled procedure which takes a list of parameters
;;;    (lambda (params) (lambda (v) ...))
;;; instead of the parameters spread out as in the source.

(define *compiler-simplifier* #f)
;;; If no "simplification" is desired 
;;;(set! *compiler-simplifier* expression)
;;; Default is to use usual simplifier
(set! *compiler-simplifier* simplify)

;;; For debugging
(define *last-expression-to-compiler #f)
(define *last-compiled-result #f)

(define-optionals* (compile-parametric n-params n-state-vars procedure (simplifier scmutils:default-object) (compiler scmutils:default-object))
  (let ((parameter-arity (procedure-arity procedure)))
    (if (default-object? simplifier) (set! simplifier *compiler-simplifier*))
    (if (default-object? compiler) (set! compiler lambda->numerical-procedure))
    (let ((param-names
	   (generate-list n-params
			  (lambda (i)
			    (string->uninterned-symbol
			     (string-append "c" (number->string i))))))
	  (params (string->uninterned-symbol "params"))
	  (state-var-names
	   (generate-list n-state-vars
			  (lambda (i)
			    (string->uninterned-symbol
			     (string-append "x" (number->string i))))))
	  (state (string->uninterned-symbol "state")))
      (let* ((state-procedure
	      (with-literal-apply-enabled
		  (lambda () (procedure param-names))))
	     (sderiv-exp
	      (flush-column
	       (simplifier
		(with-literal-apply-enabled
		    (lambda ()
		      (state-procedure
		       (list->vector state-var-names))))))))
	(let ((lexp
	       `(lambda (,params)
		  (let (,@(map (lambda (pn j)
				 `(,pn (list-ref ,params ,j)))
			       param-names
			       (iota n-params)))
		    (lambda (,state)
		      (let (,@(map (lambda (xi i)
				     `(,xi (vector-ref ,state ,i)))
				   state-var-names
				   (iota n-state-vars)))
			,sderiv-exp))))))
          (set! *last-expression-to-compiler lexp)
	  (let ((clexp (compiler lexp)))
            (set! *last-compiled-result clexp)
            clexp))))))

(define (flush-column exp)
  (if (eq? (car exp) up-constructor-name)
      (cons 'vector (cdr exp))
      exp))

  
                                        
                              
                         
                          
                       

                            
                              
                                              
                   
                          
                       
                  
                              
                               
     
                   
             
                                         
                                    


                                 
                         
                           
                                         
                      
                    
                          


                                          
                                
   
        
                                                                                                                           

                                
         

                                         
                
                                 
                   
                                                                                      
                 
                                                             
                                                             
                                                                 
                                                                      


                                  
                           
   
  
   
  
                          
                                                                                             
                                                                                               
                                                                                               
                                                                                                               
                                                                                               
                                                                                          
                                                                                           
                                                                                               
                                                                                                
                                                                                                  
                                                                                                           
  