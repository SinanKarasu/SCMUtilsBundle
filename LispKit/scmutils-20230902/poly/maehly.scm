                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define-optionals* (maehly p (x0 scmutils:default-object) (tolerance scmutils:default-object) (outer-limit scmutils:default-object))
  (if (default-object? tolerance)
      (set! tolerance *maehly-tolerance*))
  (if (default-object? x0)
      (set! x0 *maehly-x0*))
  (if (default-object? outer-limit)
      (set! outer-limit *maehly-outer-limit*))
  (let ((n (poly:degree p)))
    (let rootlp ((j 0) (roots '()))
      (if (fix:= j n)
          roots
          (let iter ((xn x0) (mpxn-1 #f))
            (let-values (((xn+1 pxn dpxn ddpxn err)
                          (maehly-improve p xn roots)))
              (let ((mpxn (magnitude pxn)))
                (cond ((or (<= mpxn *minimum-polynomial-value*)
                           (<= mpxn
                               (magnitude (* tolerance err))))
                       (rootlp (fix:+ j 1)
                               (cons xn+1 roots)))

                      #;
                      ((and mpxn-1 (n:> mpxn mpxn-1))
                       #f)

                      ((n:> (magnitude xn) outer-limit)
                       #f)
                      
                      (else
                       (iter xn+1 mpxn))))))))))

(define (maehly-improve p x roots)
  (poly/horner-with-error p x
    (lambda (px dpx ddpx err)
      (values
       (- x
          (/ (* *maehly-gain* px)
             (- dpx
                (sigma-list
                 (map (lambda (root)
                        (/ px (- x root)))
                      roots)))))
       px
       dpx
       ddpx
       err))))

(define *maehly-outer-limit* 1e10)
(define *maehly-x0* |0.1+0.1i|)
(define *maehly-tolerance* 100)

(define *maehly-gain* 0.9)
(define *minimum-polynomial-value* 1e-20)

(define (sigma-list lst)
  (let lp ((lst lst) (sum 0) (c 0))
    (if (null? lst)
        (+ sum c)
        (let ((fv (car lst)))
          (let ((t (+ sum fv)))
            (lp (cdr lst)
                t
                (+ (if (>= (magnitude sum)
                           (magnitude fv))
                       (+ (- sum t) fv)
                       (+ (- fv t) sum))
                   c)))))))




  
                                       
  
                                                                            
  

                                         
  
                  
                  
                  
                  
                   
  

                                               
  
                  
   
   
                    
                  
                   
                   
  

                                                     
  
                           
                                           
                                        
                                         
                                      
                                        
        
  

                                                   
  
                       
                       
       
                            
  
  