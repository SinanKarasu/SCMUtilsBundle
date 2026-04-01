                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (vd-choices goal-ratio minR maxR set tolerance)
  (define (parallel r1 r2)
    (/ (* r1 r2) (+ r1 r2)))
  (define (vd-ratio r1 r2)
    (/ r2 (+ r1 r2)))
  (define (acceptable-relative-error candidate)
    (let ((achieved (car candidate)))
      (<= (/ (abs (- goal-ratio achieved)) goal-ratio)
	  tolerance)))
  (define (acceptable-resistance candidate)
    (<= minR (parallel (cadr candidate) (caddr candidate)) maxR))
  (let ((all-candidates
	 (apply append
		(map (lambda (r1)
		       (map (lambda (r2)
			      (list (vd-ratio r1 r2) r1 r2))
			    set))
		     set))))
    #;
    (pp (list (length all-candidates)
	      (length (filter acceptable-relative-error
			      all-candidates))
	      (length (filter acceptable-resistance
			      all-candidates))
	      (length (filter acceptable-resistance
			      (filter acceptable-relative-error
				      all-candidates)))))
    (filter acceptable-resistance
	    (filter acceptable-relative-error
		    all-candidates))))

  
                                       
               
  
                                                          
                                                          
                                                         
                                                          
  

                                       
              
  
                              
  
  

(define (best-choice:voltage-divider goal-ratio min-impedance max-impedance resistor-choices tolerance)
  (define (ratio R1 R2)
    (/ R2 (+ R1 R2)))
  (define (parallel R1 R2)
    (/ (* R1 R2) (+ R1 R2)))
  (define (relative-error goal achieved)
    (abs (/ (- goal achieved) goal)))
  (car
   (filter (lambda (suggestion)
	     (let ((R1 (cadr suggestion)) (R2 (caddr suggestion)))
	       (< min-impedance (parallel R1 R2) max-impedance)))
	   (sort 
	    (append-map
	     (lambda (R1)
	       (map (lambda (R2)
		      (let ((e1 (list (+ R1 (* tolerance R1))
				      (- R1 (* tolerance R1))))
			    (e2 (list (+ R2 (* tolerance R2))
				      (- R2 (* tolerance R2)))))
			(let ((nominal (ratio R1 R2))
			      (deviants (list (ratio (car e1) (car e2))
					      (ratio (car e1) (cadr e2))
					      (ratio (cadr e1) (car e2))
					      (ratio (cadr e1) (cadr e2)))))
			  
			  (list (relative-error goal-ratio nominal)
				R1 R2
				nominal
				(apply max
				       (map (lambda (r) (relative-error goal-ratio r))
					    deviants))
				(apply max deviants)
				(apply min deviants)
				deviants))))							      
		    resistor-choices))
	     resistor-choices)
	    (lambda (x y)
	      (cond ((< (car x) (car y)) #t)
		    ((= (car x) (car y))
		     (< (cadr x) (cadr y)))
		    (else #f)))))))

  
                                   
                              
               
               
               
                 

                                                 
             

                                                   

                                                     

                                                     
         

                                              
  
                                                                     
  

                                              
  
                                                                     
  

                                              
  
                                                                  
  

                                              
  
                                  
  

                                              
  
                                                                     
  




                                              
  
                                                                     
  

                                               
  
                                                                     
  

                                              
  
                                                        
  

                                               
  
                                                                  
  

                                              
  
                                  
  

  

