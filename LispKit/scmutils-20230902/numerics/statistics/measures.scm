                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (chi-squared observed expected)
  (let ((n (dimension observed)))
    (assert (= n (dimension expected)))
    (sigma (lambda (i)
             (/ (square (- (ref observed i) (ref expected i)))
                (ref expected i)))
           0 (- n 1))))

(define (G-statistic observed expected)
  (let ((n (dimension observed)))
    (assert (= n (dimension expected)))
    (* 2
       (sigma (lambda (i)
                (* (ref observed i)
                   (log (/ (ref observed i)
                           (ref expected i)))))
              0 (- n 1)))))