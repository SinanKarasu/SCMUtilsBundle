                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; We define the standard singular-matrix failure continuations as follows.

(define (barf-on-zero-pivot dismiss)
  (singular-matrix-error))

(define (allow-zero-pivot dismiss)
  (dismiss))

;;; Rebind this to catch errors
(define singular-matrix-error #f)

;;; default value
(define (default-singular-matrix-error)
  (error "Singular matrix - zero pivot"))

(set! singular-matrix-error
      default-singular-matrix-error)

(define (with-singular-matrix-handler handler thunk)
  (fluid-let ((singular-matrix-error handler))
    (thunk)))

(define (handle-singularity-errors-with error-handler)
  (set! singular-matrix-error error-handler))
