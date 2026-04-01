                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Depends on scmutils files
;;; pcf.scm and 
;;; express.scm for expression-walker, pair-up, and variables-in

(define (expression:gcd-euclid p1-expr p2-expr)
  (let ((vars
         (lset-difference equal?
                          (lset-union equal?
                                      (variables-in p1-expr)
                                      (variables-in p2-expr))
                          pcf:operators-known)))
    (let ((walker
           (expression-walker
            (pair-up vars
                     (poly:new-variables (length vars))
                     pcf:operator-table))))
      (let ((f1 (walker p1-expr))
            (f2 (walker p2-expr)))
        (let ((g (poly/gcd-euclid f1 f2)))
          (pcf:->expression g vars))))))
                     

(poly:gcd-euclid '(* (- (* 5 x) (* 3 y)) (+ (* 2 x) (* 6 y)) z)
                 '(* (+ (* 2 x) (* 6 y)) (- (* 7 z) 4) z))
  
                       
  

(poly:gcd-euclid '(* (- (* 5 x) (* 3 y)) (+ (* 2 x) (* 6 y)) z)
                 '(* (+ (* 2 z) (* 6 y)) (- (* 7 z) 4) z))
  
       
  
