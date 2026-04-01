                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(make-scope 4)

(define fconstant
  (sigfun:make (constant 1)
	       (sigfun:make-span -25.6 25.6)))

(plot-trace 1 (magnitude fconstant))
;Value: (1 (-25.6 25.6 1 1))

(define tdelta
  (signal->time-function (frequency-function->signal fconstant)))

(plot-trace 2 (magnitude tdelta))
;Value: (2 (-10. 10. 0. 51.2))

(define (train f n)
  (if (= n 0)
      f
      (let* ((span (sigfun:span f))
	     (period (- (sigfun:max span) (sigfun:min span)))
	     (shift (/ period (expt 2 (+ n 1)))))
	(sigfun:make (+ (sigfun:shift (train f (- n 1)) (- shift))
			(sigfun:shift (train f (- n 1)) (+ shift)))
		     span))))

(define ttrain (train tdelta 3))

(plot-trace 3 ttrain)
;Value: (3 (-10. 10. 0. 51.2))

(define ftrain
  (signal->frequency-function (time-function->signal ttrain)))

(plot-trace 4 ftrain)
;Value: (4 (-25.6 25.6 -8. 8.))

(flush-scope)