                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; (load "/usr/local/scmutils/src/simplify/sigma-rules" rule-environment)


(define simple-base-case?
  (disjunction exact-zero? exact-one?))

(define sigma-induction
  (rule-system

   ( (sigma (? f) (? lb simple-base-case?) (+ 1 (? n)))
     none
     (+ (sigma (: f) (: lb) (: n)) ((: f) (: (+ n 1)))) )

   ( (sigma (? f) (? lb) (? lb))
     none
     ((: f) (: lb)) )

   ))

;;; ((access sigma-induction rule-environment) '(sigma cube 1 (+ 1 n)))
;;; ;Value: (+ (sigma cube 1 n) (cube (+ 1 n)))

;;; ((access sigma-induction rule-environment) '(sigma cube 3 3))
;;; ;Value: (cube 3)

(define (sigma-simplify exp)
  ((simplify-until-stable sigma-induction simplify-and-flatten) exp))

;;; (sigma-simplify '(sigma cube 1 (+ 1 n)))
;;; ;Value: (+ 1 (expt n 3) (* 3 (expt n 2)) (* 3 n) (sigma cube 1 n))
