                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

(define hanning (lambda (n) (lambda (f)
  (let* ((span (sigfun:span f))
	 (tmin (sigfun:min span))
	 (tmax (sigfun:max span))
	 (p (/ :2pi (- tmax tmin)))
	 (A (sqrt 2/3)))
    (sigfun:make (lambda (t)
		   (* (expt (* A
			       (- 1
				  (cos (* p (- t tmin)))))
			    n)
		      ((sigfun:procedure f) t)))
		 span)))))