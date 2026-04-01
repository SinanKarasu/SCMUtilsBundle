                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Aberth poly->roots experiment

(define (Aberth-roots poly)
  (let ((n (poly:degree poly)) (m (poly:lowest-order poly)))
    (cond ((fix:< n 1) '())
	  ((fix:= m 0) (Aberth-method poly))
	  (else
	   (let ((zero-roots (make-list m 0)))
	     (append zero-roots
		     (Aberth-method
                      (deflate-poly poly zero-roots))))))))

(define-optionals* (Aberth-method poly (initial-guesses scmutils:default-object))
  (let* ((n (poly:degree poly))
         (is (iota n))
         (initial-guesses
          (if (default-object? initial-guesses)
              (Aberth-initial-guesses poly n)
              initial-guesses)))
    (let glp ((zs initial-guesses))
      (let ((pzs
	     (map (lambda (z)
		    (poly/horner-with-error poly z list))
		  zs)))
        (if (Aberth-guess-good-enuf? pzs)
	    zs
            (glp (Aberth-improve zs pzs is)))))))

;;; Duane Adams (Kahan) suggests a factor of 2 safety:
(define *Aberth-guess-safety* 1)

(define (Aberth-guess-good-enuf? pzs)
  (every (lambda (pz)
	   (let ((fz (car pz)) (ez (cadddr pz)))
             (<= (magnitude fz)
                 (* *Aberth-guess-safety* (magnitude ez)))))
	 pzs))

(define (Aberth-improve zs pzs is)
  (let* ((zsv (list->vector zs))
         (hs
	  (map (lambda (k)
		 (apply +
			(map (lambda (j)
			       (if (= j k)
				   0
				   (/ 1
				      (- (vector-ref zsv k)
					 (vector-ref zsv j)))))
			     is)))
	       is))
         (better-guesses
	  (map (lambda (z pz h)
		 (let ((f (car pz)) (df (cadr pz)))
		   (let ((f/df (/ f df)))
		     (- z
                        (/ f/df
			   (- 1 (* f/df h)))))))
	       zs pzs hs)))
    better-guesses))

(define (Aberth-initial-guesses poly n)
  (make-initialized-list n
			 (lambda (i)
			   (let ((m (+ 0.5 (random 1.5)))
				 (a (- (random :2pi) :pi)))
			     (make-polar m a)))))))))

;;; Examples
  
                                      
  
                                          
                                          
                                            
  

                                                  
  
                      
                                           
                                         
                                          
                                          
                                          
                                          
                                        
                                          
  

                                              
  
                                         
                                          
                                          
                                          
                                          
         
  

                                              
  
                                                   
  
  