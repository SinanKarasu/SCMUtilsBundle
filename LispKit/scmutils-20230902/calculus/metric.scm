                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Metrics 

;;; A metric is a function that takes two vector fields and produces a
;;; function on the manifold.

  
                            
                     

                                                   

                         
                                               

                          
               
                                 
                                
            
                

                                             
                                             

                         
                                                
          
                               
                         
                              
                        
                          
              
  

                                  

                   
                                         

                           
                      
                      
                      
                                      


                                  

                                        
                                                    

                                   
                           
                                                     
                             

                      
                                        
                                         
                                         
          
                                          
                                              
                                        
        
                                           
  
  

  
                                                            
                                                              
              
                                  
                              
                  
                           
          
                         
                                
                   

                                                            
                                  
                                                        
                                         
                       
                     
                       
             
                       
                    
                          
                          
  

(define (coordinate-system->metric-components coordsys)
  (let* ((n (coordsys 'dimension))
	 (xi->x	;assumes internal rectangular representation
	  (compose manifold-point-representation
		   (point coordsys))))
    (embedding-map->metric-components n xi->x)))

(define (embedding-map->metric-components n xi->rectangular)
  (let ((h (D xi->rectangular)))
    (if (= n 1)
	(down (down (dot-product h h)))
	(s:generate n 'down
		    (lambda (i)
		      (s:generate n 'down
				  (lambda (j)
				    (dot-product (ref h i)
						 (ref h j)))))))))

  
                                                                         
  
                  
                           
                                                     
  
  

(define (coordinate-system->metric coordinate-system)
  (let* ((basis (coordinate-system->basis coordinate-system))
	 (|1form-basis| (basis->1form-basis basis))
	 (->components
	  (coordinate-system->metric-components coordinate-system))
	 (Chi (chart coordinate-system)))
  (define the-metric (lambda (v1 v2) (lambda (m)
    (let ((gcoeffs (->components (Chi m))))
      (* (* gcoeffs ((|1form-basis| v1) m))
	 ((|1form-basis| v2) m))))))
  (declare-argument-types! the-metric
			   (list vector-field? vector-field?))
  the-metric))

  
                     
                         
                                                         
                                                     
                                                      
                                                 
  
                  
                           
                                                     
  
  

(define (coordinate-system->inverse-metric coordinate-system)
  (let* ((basis (coordinate-system->basis coordinate-system))
	 (vector-basis (basis->vector-basis basis))
	 (->components
	  (/ 1
	     (coordinate-system->metric-components coordinate-system)))
	 (Chi (chart coordinate-system)))
  (define the-inverse-metric (lambda (w1 w2) (lambda (m)
    (let ((gcoeffs (->components (Chi m))))
      (* (* gcoeffs
	    (s:map/r (lambda (e) ((w1 e) m))
		     vector-basis))
	 (s:map/r (lambda (e) ((w2 e) m))
		  vector-basis))))))
  (declare-argument-types! the-inverse-metric
			   (list |1form-field?| |1form-field?|))
  the-inverse-metric))

  
                     
                         
                                                                 
                                                     
                                                     
                                                
  
              
                             
                                                       
  
  

;;; Symbolic metrics are often useful for testing.

(define (make-metric name coordinate-system)
  (define (gij i j)
    (if (<= i j)
	(literal-manifold-function
	 (string->symbol
	  (string-append (symbol->string name)
			 "_"
			 (number->string i)
			 (number->string j)))
	 coordinate-system)
	(gij j i)))
  gij)
				    
(define (literal-metric name coordinate-system)
  ;; Flat coordinate systems here only.
  (let ((basis (coordinate-system->basis coordinate-system)))
    (let ((|1form-basis| (basis->1form-basis basis))
	  (gij (make-metric name coordinate-system)))
      (let ((n (s:dimension |1form-basis|)))
	(let ((gcoeffs
	       (s:generate n 'down
			   (lambda (i)
			     (s:generate n 'down
					 (lambda (j)
					   (gij i j)))))))
	  (define (the-metric v1 v2)
	    (* (* gcoeffs (|1form-basis| v1))
	       (|1form-basis| v2)))
	  (declare-argument-types! the-metric
				   (list vector-field? vector-field?))
	  the-metric)))))
  
                                           

                     

                                  
                                        
                                         
                                             
          
                                                                   
                                                                   
                                                                   
                                                                   
                                                                   
                                                                   
                                                                   
                                                                   
                                                                    
  
  

(define (components->metric components basis)
  (let ((|1form-basis| (basis->1form-basis basis)))
    (define (the-metric v1 v2)
      (* (|1form-basis| v1) (* components (|1form-basis| v2))))
    the-metric))

  
                    
                                             
                                                   
                          
                              
                          
                 
                     
  

(define (metric->components metric basis)
  (let ((vector-basis (basis->vector-basis basis)))
    (s:map/r (lambda (e_i)
	       (s:map/r (lambda (e_j)
			  (metric e_i e_j))
			vector-basis))
	     vector-basis)))


;;; Given a metric and a basis, to compute the inverse metric

(define (metric->inverse-components metric basis)
  (define (the-coeffs m)
    (let ((g_ij ((metric->components metric basis) m))
	  (|1form-basis| (basis->1form-basis basis)))
      (let ((g^ij
	     (s:inverse (typical-object |1form-basis|)
			g_ij
			(typical-object |1form-basis|))))
	 g^ij)))
  the-coeffs)    

  
                                                                
                                                 
                                                
                                          
               
                                           
            
                                       
             
  

  
                    
                                    
                                    
               
                                                      
                                                          
                                          
                                     
                                             
                                       
                     
  

(define (metric:invert metric basis)
  (define (the-inverse-metric w1 w2)
    (let ((vector-basis (basis->vector-basis basis))
	  (g^ij (metric->inverse-components metric basis)))
      (* (* g^ij (s:map/r w1 vector-basis))
	 (s:map/r w2 vector-basis))))
  (declare-argument-types! the-inverse-metric
			   (list |1form-field?| |1form-field?|))
  the-inverse-metric)

  
                                        
                                                    

                                   
                           
                                                     
                             

                                               
                                           
                                            
                                         
          
                                                     
                                                        
                                                        
                                                      
                                 
  

                     

    
                           
                                
                                
                          
                                       
                       
                  
                         
                                                   
                                                         
               
          
                                      
  
  

;;; over a map

(define (metric-over-map mu:N->M g-on-M)
  (define (vector-field-over-map->vector-field V-over-mu n) 
    ;; This helper has no clear meaning.
    (procedure->vector-field
     (lambda (f)
       (lambda (m)
	 ;;(assert (= m (mu:N->M n)))
	 ((V-over-mu f) n)))
     `(vector-field-over-map->vector-field
       ,(diffop-name V-over-mu))))
  (define (the-metric v1 v2)
    (lambda (n)
      ((g-on-M
	(vector-field-over-map->vector-field v1 n)
	(vector-field-over-map->vector-field v2 n))
       (mu:N->M n))))
  (declare-argument-types! the-metric
			   (list vector-field? vector-field?))
  the-metric)

;;; Raising and lowering indices...

;;; To make a vector field into a one-form field 
;;;  ie a (1,0) tensor into a (0,1) tensor

(define lower (lambda (metric) (lambda (u)
  (define (omega v)
    (metric v u))
  (procedure->1form-field omega
    `(lower ,(diffop-name u)
	    ,(diffop-name metric))))))

(define vector-field->1form-field lower)
(define drop1 lower)


;;; To make a one-form field  into a vector field
;;;  ie a (0,1) tensor into a (1,0) tensor

(define (raise metric basis)
  (let ((gi (metric:invert metric basis)))
    (lambda (omega)
      (define v
	(contract (lambda (e_i e~i)
		    (* (gi omega e~i) e_i))
		  basis))
      (procedure->vector-field v
	`(raise ,(diffop-name omega)
		,(diffop-name metric))))))

(define |1form-field->vector-field| raise)
(define raise1 raise)

;;; For making a (2,0) tensor into a (0,2) tensor

(define drop2 (lambda (metric-tensor basis) (lambda (tensor)
  (define (omega v1 v2)
    (contract
     (lambda (e1 w1)
       (contract
	(lambda (e2 w2)
	  (* (metric-tensor v1 e1)
	     (tensor w1 w2)
	     (metric-tensor e2 v2)))
	basis))
     basis))
  ;; [scmutils-lispkit] stripped MIT declare form
  omega)))


;;; For making a (0,2) tensor into a (2,0) tensor

(define (raise2 metric-tensor basis)
  (let ((gi (metric:invert metric-tensor basis)))
    (lambda (tensor02)
      (define (v2 omega1 omega2)
	(contract
	 (lambda (e1 w1)
	   (contract
	    (lambda (e2 w2)
	      (* (gi omega1 w1)
		 (tensor02 e1 e2)
		 (gi w2 omega2)))
	    basis))
	 basis))
      ;; [scmutils-lispkit] stripped MIT declare form
      v2)))


;;; To compute the trace of a (0,2) tensor

(define (trace2down metric-tensor basis)
  (let ((inverse-metric-tensor
         (metric:invert metric-tensor basis)))
    (lambda (tensor02)
      (define f
	(contract
	 (lambda (e1 w1)
	   (contract
	    (lambda (e2 w2)
	      (* (inverse-metric-tensor w1 w2)
		 (tensor02 e1 e2)))
	    basis))
	 basis))
      ;; [scmutils-lispkit] stripped MIT declare form
      f)))


;;; To compute the trace of a (2,0) tensor

(define trace2up (lambda (metric-tensor basis) (lambda (tensor20)
  (define f
    (contract
     (lambda (e1 w1)
       (contract
	(lambda (e2 w2)
	  (* (metric-tensor e1 e2)
	     (tensor20 w1 w2)))
	basis))
     basis))
  ;; [scmutils-lispkit] stripped MIT declare form
  f)))



;;; Note: raise needs an extra argument -- the basis -- why?
  
    
                           
                                      
                                     
                                     
          
                                          
                                          
                                          
                                           
  

    
                                    
                                                                
                                                          
                          
                                     
          
                                                    
                                                     
  
  

;;; Unfortunately raise is very expensive because the matrix is
;;; inverted for each manifold point.

(define (sharpen metric basis m)
  (let ((g^ij ((metric->inverse-components metric basis) m))
	(vector-basis (basis->vector-basis basis))
	(|1form-basis| (basis->1form-basis basis)))
    (define (sharp |1form-field|)
      (let ((|1form-coeffs|
	     (s:map/r (lambda (ei) ((|1form-field| ei) m))
		      vector-basis)))
	(let ((vector-coeffs (* g^ij |1form-coeffs|)))
	  (s:sigma/r * vector-coeffs vector-basis))))
    sharp))
    
  
    
                                                                        
                                                                
                                                          
                          
                                     

          
                                                    
                                                     
  
  

;;; Useful metrics


(define S2-metric
  (let* ((chart
	  (S2-spherical 'coordinate-functions))
	 (theta (ref chart 0))
	 (phi (ref chart 1))
	 (|1form-basis|
	  (S2-spherical 'coordinate-basis-1form-fields))
	 (dtheta (ref |1form-basis| 0))
	 (dphi (ref |1form-basis| 1)))

    (define (the-metric v1 v2)
      (+ (* (dtheta v1) (dtheta v2))
	 (* (expt (sin theta) 2)
	    (dphi v1) (dphi v2))))
    (declare-argument-types! the-metric
			     (list vector-field? vector-field?))
    the-metric))
