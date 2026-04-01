                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Extension of Scheme for amb
;;;   amb is the ambiguous operator of McCarthy.

;;; (load "stack-queue.scm")

(define-syntax amb
  (sc-macro-transformer
   (lambda (form uenv)
     `(amb-list
       (list ,@(map (lambda (arg)
		      `(lambda ()
			 ,(close-syntax arg uenv)))
		    (cdr form)))))))

(define *number-of-calls-to-fail* 0)	;for metering.

(define (amb-list alternatives)
  (if (null? alternatives)
      (set! *number-of-calls-to-fail*
	    (+ *number-of-calls-to-fail* 1)))
  (call-with-current-continuation
   (lambda (k)
     (add-to-search-schedule
      (map (lambda (alternative)
             (lambda ()
               (within-continuation k alternative)))
           alternatives))
     (yield))))


;;; amb-set! is an assignment operator
;;;  that gets undone on backtracking.

(define-syntax amb-set!
  (sc-macro-transformer
   (lambda (form uenv)
     (compile-amb-set (cadr form) (caddr form) uenv))))

(define (compile-amb-set var val-expr uenv)
  (let ((var (close-syntax var uenv))
        (val (close-syntax val-expr uenv)))
    `(let ((old-value ,var))
       (effect-wrapper
        (lambda ()
          (set! ,var ,val))
        (lambda ()
          (set! ,var old-value))))))


;;; A general wrapper for undoable effects, when doing depth-first only!

(define (effect-wrapper doer undoer)
  (assert (eq? add-to-search-schedule add-to-depth-first-search-schedule)
	  "Undoable effects make sense only in depth-first search")
  (force-next
   (lambda () (undoer) (yield)))
  (doer))

;;; Alternative search strategy wrappers

(define (with-depth-first-schedule thunk)
  (call-with-current-continuation
   (lambda (k)
     (fluid-let ((add-to-search-schedule
		  add-to-depth-first-search-schedule)
		 (*search-schedule* (empty-search-schedule))
		 (*top-level* k))
       (thunk)))))

(define (with-breadth-first-schedule thunk)
  (call-with-current-continuation
   (lambda (k)
     (fluid-let ((add-to-search-schedule
		  add-to-breadth-first-search-schedule)
		 (*search-schedule* (empty-search-schedule))
		 (*top-level* k))
       (thunk)))))


;;; Representation of the search schedule

(define *search-schedule* #f)

(define (empty-search-schedule)
  (make-stack&queue))

(define (yield)
  (if (stack&queue-empty? *search-schedule*)
      (*top-level* #f)
      ((pop! *search-schedule*))))

(define (force-next thunk)
  (push! *search-schedule* thunk))

;;; Alternative search strategies

(define (add-to-depth-first-search-schedule alternatives)
  (for-each (lambda (alternative)
	      (push! *search-schedule* alternative))
	    (reverse alternatives)))

(define (add-to-breadth-first-search-schedule alternatives)
  (for-each (lambda (alternative)
	      (add-to-end! *search-schedule* alternative))
	    alternatives))

;;; For incremental interactive experiments from REPL.

(define (init-amb)
  (set! *search-schedule* (empty-search-schedule))
  (set! *number-of-calls-to-fail* 0)
  'done)

(define add-to-search-schedule ;; Default is depth 1st
  add-to-depth-first-search-schedule)

(define *top-level*
  (lambda (ignore)
    (display ";No more alternatives\n")
    (abort->top-level)))



;;; Utilities

(define (require p)
  (if (not p) (amb)))


(define (distinct? items)
  (cond ((null? items)
         #t)
        ((null? (cdr items))
         #t)
        ((member (car items) (cdr items) simple:equal?)
         #f)
        (else (distinct? (cdr items)))))

  
                                     

                                 
            
                          
                   
                            
                       
                              
                              
           
  
                                                     

                                                     
   
     
        
        
     
        
        
   
     
        
        
     
        
        
   
     
        
        
     
        
        
          

                                                       

                                                       
   
   
   
     
     
     
     
     
     
        
        
        
        
        
        
        
        
        
        
        
        
          
  

                                       

                                   
            
                                      
                             
                    
                            
                                   
                           
                          
                           
              
  
                                                        

                                                       
              
             
               
                               
                
                    
              
             
               
                               
                
                    
              
             
               
                               
                
                    
          
  

                              

                                               
                         

                                        

                                       
                                  
                                  
                                    
                                                 
                        

                             
                                        

  
                            
              
                                        
             
       
        
         
         
         
          
         
          
          
          
          
          
          
          
          
          
         
          
          
          
          
          
          
          
          
          
          
          
          
          
      
  

                                           

                                       

                                               
                                          
                                          
                                            
                                                 
                        
  

(define (an-integer-between low high)
  (require (<= low high))
  (amb low
       (an-integer-between (+ low 1) high)))

;; A useful device:

(define-optionals* (amb-collect-values result-thunk (limit scmutils:default-object))
  (call-with-current-continuation
   (lambda (k)
     (let ((values '()) (count 0))
       (fluid-let ((*top-level* (lambda (ignore) (k values)))
                   (*search-schedule* (empty-search-schedule)))
         (let ((value (result-thunk)))
           (set! values (cons value values))
           (set! count (+ count 1))
           (if (and (not (default-object? limit))
                    (>= count limit))
               (k values))
           (amb)))))))
  
                          
              
                                    
                            
                                                        
                                       
                                                         
                      
                                                     
                     
                                                        
                
                                                 
                                                  
                                                 
                                                  
                                                 
                                                  
                                                 
                                                  
                                                 
                                                  
          
  
