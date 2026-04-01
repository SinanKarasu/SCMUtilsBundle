                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define *suppressed-argument-list* '())

(define *suppressed-argument-list-counter* 0)

(define (suppress-arguments arguments)
  (let ((n (+ (length *suppressed-argument-list*) 1)))
    (set! *suppressed-argument-list-counter*
	  (+ *suppressed-argument-list-counter* 1))
    (set! *suppressed-argument-list*
	  (cons (cons arguments
		      (symbol "args."
			      *suppressed-argument-list-counter*))
		*suppressed-argument-list*))
    n))

(define (show-suppressed-arguments)
  (pp (map (lambda (al)
	     `(,(cdr al) = ,@(car al)))
	   *suppressed-argument-list*)))

(define (clear-arguments)
  (set! *suppressed-argument-list* '())
  (set! *suppressed-argument-list-counter* 0)
  0)

(define (arg-suppressor expression)
  (if (pair? expression)
      (let ((v (assoc (cdr expression) *suppressed-argument-list*)))
	(if v
	    (list (arg-suppressor (car expression)) (cdr v))
	    (cons (arg-suppressor (car expression))
		  (arg-suppressor (cdr expression)))))
      expression))

  
               

                                             
                                                                
                                                
  
     
   
    
                                                           
                      
         
         
                                                      
                                                          
             
            
  

                                    

                           
             
                                                          
                                                       
       

                                           
       


                                  

                                             
                                                                
                                                
  
     
                                                                               
                                                                                
                                                                               
                                                                                 
  

                           
                               
                
                
                                                             
                                                          
  
