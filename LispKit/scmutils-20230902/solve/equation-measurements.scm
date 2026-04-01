                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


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
	  ((list? expr)
	   (apply max (map lp expr)))
	  (else 0))))))

(define (less-difficult? eqn1 eqn2)
  (< (equation-difficulty eqn1)
     (equation-difficulty eqn2)))



(define (fewer-variables? eqn1 eqn2)
  (< (length (equation-variables eqn1))
     (length (equation-variables eqn2))))