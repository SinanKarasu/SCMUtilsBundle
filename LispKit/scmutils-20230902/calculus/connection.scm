                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; A metric induces a torsion-free connection			       

;;; We reserve *Christoffel* and Christoffel? for Christoffel type 2

(define (make-Christoffel-1 symbols basis)
  (list '*Christoffel-1* symbols basis))
	       
(define (metric->Christoffel-1 metric basis)
  (assert (coordinate-basis? basis))
  (let ((vector-basis (basis->vector-basis basis)))
    (make-Christoffel-1
     (s:map/r (lambda (e_k)
		(s:map/r (lambda (e_j)
			   (s:map/r (lambda (e_i)
				      (* 1/2 (- (+ (e_k (metric e_i e_j))
						   (e_j (metric e_i e_k)))
						(e_i (metric e_j e_k)))))
				    vector-basis))
			 vector-basis))
	      vector-basis)
     basis)))

  
                         
                                               

                          
               
                                 
                                
            
                

                           
                                           
                                              
                                                
          
     
                                                                        
                                                            
                                                                 
  
  

  
                                                                  

                                            
                                         
                                           
                                                    
                                           
                                   
                                 
             
                              
                           
                               
                                  
                        
                    
                 
                                                    
                             
         
                      
          
                    
                                      
                               
                       
                             
                          
                              
                               
                       
                    
                      
                


                           
                                           
                                              
                                                
          
                    
                                          
                                                
                                              
  
                
  

  
                               

                                        

          
                                                         
                         
          
                                                         
                         
          
                                                         
                         

                                   
                           
                                                     
                             

                      
                                        
                                         
                                         
          
                                                       
                                                       
                                                       
                                                        
  

                                                    

                           
                                                        
                                         
          
     
      
                                            
                                         
                                  
                                            
                                              
      
                                            
                                             
                                       
                                          
                                               
  
  

(define (metric->Christoffel-2 metric basis)
  (assert (coordinate-basis? basis))
  (let ((gi (metric:invert metric basis)))
    (let ((vector-basis (basis->vector-basis basis))
	  (|1form-basis| (basis->1form-basis basis)))
      (make-Christoffel
       (s:map/r (lambda (e_k)
		  (s:map/r (lambda (e_j)
			     (s:map/r (lambda (w_i)
					(contract
					 (lambda (e_m w_m)
					   (* (gi w_i w_m)
					      (* 1/2
						 (- (+ (e_k (metric e_m e_j))
						       (e_j (metric e_m e_k)))
						    (e_m (metric e_j e_k))))))
					 basis))
				      |1form-basis|))
			   vector-basis))
		vector-basis)
       basis))))

  
                           
                                           
                                              
                                                
          
     
                                                     
                                           
                                                
  
  

(define (literal-Christoffel-names name scripts n)
  (define (Gijk i j k)
    (define (tex s)
      (cond ((eq? s 'up) "^")
	    ((eq? s 'down) "_")
	    (else (error "Bad scripts"))))
    (string->symbol
     (string-append (symbol->string name)
		    (tex (car scripts))
		    (number->string i)
		    (number->string j)
		    (tex (caddr scripts))
		    (number->string k))))
  (assert (eq? (car scripts) (cadr scripts)))
  (s:generate n (car scripts)
    (lambda (i)
      (s:generate n (cadr scripts)
	(lambda (j)
	  (s:generate n (caddr scripts)
	    (lambda (k)
	      (Gijk i j k))))))))

(define (literal-Christoffel-1 name coordsys)
  (let ((n (coordinate-system-dimension coordsys)))
    (make-Christoffel-1
     (s:map/r (lambda (name)
		(literal-manifold-function name coordsys))
	      (literal-Christoffel-names name '(down down down) n))
     (coordinate-system->basis coordsys))))

(define (literal-Christoffel-2 name coordsys)
  (let ((n (coordinate-system-dimension coordsys)))
    (make-Christoffel
     (s:map/r (lambda (name)
		(literal-manifold-function name coordsys))
	      (literal-Christoffel-names name '(down down up) n))
     (coordinate-system->basis coordsys))))

(define (literal-Cartan name coordsys)
  (Christoffel->Cartan (literal-Christoffel-2 name coordsys)))

  
                                           
            

                                  
        
  

  
                       

                                          

                    
                                    

                   
                                   

                            
                        
                  
                               

           
                        
                                                     
                

         
          
     
               
                      
                     
                        
  

                                 

                      

                                          

                    
                                    

                   
                   
                          
          
                    
                    
                          
                       
                                     

                         
             
                                                          
                                   
           
                  
              
                    
          
                 
             
                    
                
                                         
                                                             
                           
                        
                            
                     
            
  

  
                          
                                                   

                        
                                             

                       
                                       

                                
                        
                  
                               
                           
                               

           
                        
                                                             
                    

         
          
     
                                                    
                                                                               
                       
                                           
                                                                            
  

                                  

                       
                   
                          
          
                                                         
                                                                                    
                            
                                         
                                                                           
                                         

                         

             
                                                              
                                   
           
                  
              
                    
          
                 
             
                    
                
                                         
                                              
                       
                                  
                               
                                   
                          
            
  

;;; Connections for non-coordinate basis -- MTW p.210

;;; c_ijk = g_kl c_ij^l = g_kl e^l([e_i, e_j])

(define (structure-constant e_i e_j e_k basis metric)
  (contract
   (lambda (e_l w_l)
     (* (metric e_k e_l)
	(w_l (commutator e_i e_j))))
   basis))

(define (metric->connection-1 metric basis)
  (let ((vector-basis (basis->vector-basis basis))
	(|1form-basis| (basis->1form-basis basis)))
    (make-Christoffel
     (s:map/r
      (lambda (e_k)
	(s:map/r
	 (lambda (e_j)
	   (s:map/r
	    (lambda (e_i)
	      (* 1/2 (+ (- (+ (e_k (metric e_i e_j))
			      (e_j (metric e_i e_k)))
			   (e_i (metric e_j e_k)))
			(- (+ (structure-constant e_i e_j e_k basis metric)
			      (structure-constant e_i e_k e_j basis metric))
			   (structure-constant e_j e_k e_i basis metric)))))
	    vector-basis))
	 vector-basis))
      vector-basis)
     basis)))


;;; Sam Ritchie Nov 2021 speedup hack
;;; See end of general/memoize.scm

(define (metric->connection-2 metric basis)
  (let ((metric (samritchie-memoizer metric))
        (vector-basis (basis->vector-basis basis))
	(|1form-basis| (basis->1form-basis basis))
	(inverse-metric (metric:invert metric basis)))
    (make-Christoffel
     (s:map/r
      (lambda (e_k)
	(s:map/r
	 (lambda (e_j)
	   (s:map/r
	    (lambda (w_i)
	      (contract
	       (lambda (e_m w_m)
		 (* (inverse-metric w_i w_m)
		    (* 1/2 (+ (- (+ (e_k (metric e_m e_j))
				    (e_j (metric e_m e_k)))
				 (e_m (metric e_j e_k)))
			      (- (+ (structure-constant e_m e_j e_k basis metric)
				    (structure-constant e_m e_k e_j basis metric))
				 (structure-constant e_j e_k e_m basis metric))))))
	       basis))
	    |1form-basis|))
	 vector-basis))
      vector-basis)
     basis)))

  
                                   

                                  
                                                              

                               
                                               

                                              
                                   
                        
                  
                               
                           
                                   

                                
                                                        

                                                        
                                 
     
                     
                                     

                                                       
                                              
                                                    
                                                              
                       

                                                 
                                                              
                                                        

                                                               
                                                          
                               
          
                                                          
  

                                      
                                                                
                                                                 
                               
          
  
  

                                      
                                                                
                                                                 
                               
          
 
  

                                      
                                                                
                                                                 
                               
          
 
  

                                      
                                                                
                                                                 
                               
          
 
  

                           
                                                            
                                                    
                               
          
     
                                                                   
                                                                   
                                                                                
                     
                           
                                                     
                                                                     
  

           
            
             
                           
                                                            
                                                    
                                 

         
          
     
                                                           
                                                           
                                                                        
                   
                         
                                                   
                                                                   
  
                                                            

  
                                
                 
               

                    
                                 

                    
                                        

                    
       

                    
       

                    
        

                    
        
  

                                                             
                   
                                   
          
                                    
                             
                             
                              
                                    
                             
                             
                              
                                    
                                
                                 
                              
                                    
                                
                                                          
             
          
                                          
          
                                              

                     
         
                
            
                  
               
                      
           
                  
              
                                       
                   
                                        
                          
                                                                
                           
                             
                                     
                                         
                                      
                          
             
  

