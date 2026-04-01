                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define foo (roots->poly '(0 -1 -2 -3 -4 -5 -6 -7 -8 -9 -10)))
         

(poly->roots foo)
  
      
      
                      
                     
                     
                     
                     
                     
                     
                       
  

(define (test-improver-method method)
  (lambda (p x)
    (poly:horners-rule-with-error p x
      (lambda (v dv ddv err)
        ((method p) x
         (list v dv ddv err)
         (lambda (new-x) new-x)
         (lambda () 'failed))))))
                          

((test-improver-method poly-newton-method) foo  -6.999999999924653)
                        

((test-improver-method poly-laguerre-method) foo  -6.999999999924653)
                        


(define (unknown-method p)
  (define (the-improver x vpx/err succeed fail)
    (let ((vpx (car vpx/err))
          (dvpx (cadr vpx/err))
          (ddvpx (caddr vpx/err))
          (err (cadddr vpx/err)))
      (- x (/ (* vpx dvpx) (- (square dvpx) (* vpx ddvpx))))))
  the-improver)


((test-improver-method unknown-method) foo  -6.999999999924653)
                        



(define bar (roots->poly '(-1 -1 0 1 1 1 2)))
         

(poly->roots bar)
  
                             
  

((test-improver-method unknown-method) bar 1.1)
                       

((test-improver-method unknown-method) bar .9990071772474325)
                       

((test-improver-method unknown-method) bar .9999011771884875)
                       

((test-improver-method unknown-method) bar .99)
                       

((test-improver-method unknown-method) bar .9999790221358632)
                       
