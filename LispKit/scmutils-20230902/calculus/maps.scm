                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Maps between manifolds.

;;; If we have a function on a manifold M and a map from manifold N to
;;; manifold M we can define a function on N:

(define pullback-function (lambda (mu:N->M) (lambda (f-on-M)
  (compose f-on-M mu:N->M))))


;;; If we have an inverse map mu^-1:M->N, we can push a function
;;; on N forward through the map:

(define pushforward-function (lambda (mu^-1:M->N) (lambda (f-on-N)
  (compose f-on-N mu^-1:M->N))))



;;; The map between manifolds induces various ways to transport
;;; vectors from one manifold to another.  The simplest of these is
;;; the differential.

;;; The differential of a function mu:N->M from N to M takes a vector
;;; field on the source manifold N to a vector field-like operator on
;;; the target manifold M.  This results in a vector field over the
;;; map mu:N->M.  The result takes directional derivatives of
;;; functions defined on M, at points of M that are targets of points
;;; of N.

(define differential-of-map (lambda (mu:N->M) (lambda (v-on-N)
  (define (v-on-M g-on-M)
    (v-on-N (compose g-on-M mu:N->M)))
  (assert (vector-field? v-on-N))
  (procedure->vector-field v-on-M
			   `((d ,(diffop-name mu:N->M))
			     ,(diffop-name v-on-N))))))


(define differential differential-of-map)

;;; For a long time we were confused between the concepts of
;;; differential and pushforward.  The resolution seems to be that the
;;; differential takes the manifold position in the source manifold
;;; and the pushforward takes the manifold position in the target
;;; manifold of the map.  So the pushforward needs an inverse map to
;;; define it and so the pushforward is not a very useful idea.

(define pushforward-vector (lambda (mu:N->M mu^-1:M->N) (lambda (v-on-N)
  ;; Assume (compose mu^-1:M->N mu:N->M) = identity
  (procedure->vector-field
   (lambda (f)
     (compose (((differential mu:N->M) v-on-N) f) mu^-1:M->N))
   `((pushforward ,(diffop-name mu:N->M))
     ,(diffop-name v-on-N))))))

(define (literal-manifold-map name source target)
  (let ((n (source 'dimension))
	(m (target 'dimension)))
    (let ((sig (if (fix:= n 1) (-> Real Real) (-> (UP* Real n) Real))))
      (compose (target '->point)
	       (s:generate m 'up
			   (lambda (i)
			     (literal-function
			      (string->symbol
			       (string-append (symbol->string name)
					      "^"
					      (number->string i)))
			      sig)))
	       (source '->coords)))))


  
                                                                 
                                          

                                           

                                                            

                                                 

                                                                 


                                                    
                                          

                                            
          
         
  

                                                                     
          
         
  

                                  
          
  
  

                                                           
          
  
  

                                            
          
  
  

                                                                     
          
  
  

                                  
          
  
  

                                                           
          
  
  

                                           
          
 
  

                                                                    
          
 
  

                                 
          
  
  

                                                          
          
  
  

                                               
          
 
  

                                                                        
          
 
  

                                     
          
 
  

                                                              
          
 
  
  

  
                                        
                                                        

                                

                                                      

                                            

                                  
                                 
          
                                                               
                                                                
  

                                   
                                 
          
             
  
    
                                   
                                 
          
             
  


                                                                      
                                                     

                                              

                                              

                                                        

                                              
                                 
                              

                                                                    
           

                    
                               
            
              
                                  
                                  
                     
          
                                          
                                        
                                                
                                               
  

                              

          
                                  
                                 
                                
                         

         
                                                         
                              


                                  
                               
          
                                                             
                                                            
  
  

;;; Another way to obtain a vector field over a map is to start with a
;;; vector field on the target manifold.  Given a vector field v-on-M
;;; and a map mu:N->M, we obtain a vector field over the map.  This is
;;; a thing like a vector field on M restricted to the targets of
;;; mu:N->M and evaluated on points of N.

(define vector-field->vector-field-over-map (lambda (mu:N->M) (lambda (v-on-M)
  (procedure->vector-field
   (lambda (f-on-M)
     (compose (v-on-M f-on-M)
	      mu:N->M))
   `((vector-field->vector-field-over-map ,(diffop-name mu:N->M))
     ,(diffop-name v-on-M))))))

;;; A form field can also be transported across a map.  Given a form
;;; field on M and a map mu:N->M, we obtain a thing like a form field
;;; on M that measures vectors over the map mu:N->M and is evaluated
;;; on points of N.
  
                                               
                         
                      
                
               
                                                    
               
                                                  
                             
  

(define form-field->form-field-over-map (lambda (mu:N->M) (lambda (w-on-M)
  
  (define (vector-field-over-map->vector-field V-over-mu n) 
    ;; This helper has no clear meaning.
    (procedure->vector-field
     (lambda (f)
       (lambda (m)
	 ;;(assert (= m (mu:N->M n)))
	 ((V-over-mu f) n)))
     `(vector-field-over-map->vector-field
       ,(diffop-name V-over-mu))))

  (procedure->nform-field
   (lambda vectors-over-map
     (assert (= (length vectors-over-map) (get-rank w-on-M)))
     (lambda (n)
       ((apply w-on-M
	       (map (lambda (V-over-mu)
		      (vector-field-over-map->vector-field V-over-mu n))
		    vectors-over-map))
	(mu:N->M n))))
   (get-rank w-on-M)
   `((form-field->form-field-over-map ,(diffop-name mu:N->M))
     ,(diffop-name w-on-M))))))

(define (basis->basis-over-map mu:N->M basis-on-M)
  (let ((vector-basis-on-M (basis->vector-basis basis-on-M))
	(dual-basis-on-M (basis->1form-basis basis-on-M)))
    (make-basis
     (s:map/r (vector-field->vector-field-over-map mu:N->M)
	      vector-basis-on-M)
     (s:map/r (form-field->form-field-over-map mu:N->M)
	      dual-basis-on-M))))

  
                                                   

                                                 

                              
          
                                  
                                 
                                
                         

                                                             
                               
          
                                        
  

                                                    
                                
                               
          
             
  

           
                           
                                             

    
                           
                             
                           
          
                          
  

    
                           
                            
                           
          
                              
  
  

;;; The following helper is used to define pullbacks of forms.
  
                                                  
                          
                   
                
                                   
                                         
          
     
                                          
                             

                                      

                                             
                         
                   
                
                   
                                             
               
                                      
                                 

                                             
                         
                   
                                                            
                                       
                                      
                                 

                                       
                                  
               
                                         
                    
                    
                                   
              
                       
                                            
          
                      
                                       
       
                                         
                                       
  
;;; The general case
;;; ((mu^* w) v) = w (mu_* v) = (w^mu ((d mu) v))

(define pullback-form (lambda (mu:N->M) (lambda (omega-on-M)
  (let ((k (get-rank omega-on-M)))
    (if (= k 0)
	((pullback-function mu:N->M) omega-on-M)
	(procedure->nform-field
	 (lambda vectors-on-N
	   (apply ((form-field->form-field-over-map mu:N->M) omega-on-M)
		  (map (differential mu:N->M)
		       vectors-on-N)))
	 k
	 `((pullback ,(diffop-name mu:N->M))
	   ,(diffop-name omega-on-M))))))))

(define (pullback-vector-field mu:N->M mu^-1:M->N)
  (pushforward-vector mu^-1:M->N mu:N->M))

(define pullback (opt*-lambda (mu:N->M (mu^-1:M->N scmutils:default-object)) (lambda (thing)
  (if (vector-field? thing)
      (if (default-object? mu^-1:M->N)
	  (error "Pullback vector needs inverse map")
	  ((pullback-vector-field mu:N->M mu^-1:M->N) thing))
      ((pullback-form mu:N->M) thing)))))

  
                       
                               
          
                          
  

    
                                
                            
          
             
  

    
                  
                         
              
                            
          
 
  

  

  
                                           

                                                 

          
          
                    
                              
                                  
                                  
                                  
                                 
                                   
                        

    
                                
                                       
          
                                   
  

    
                                
                                       
          
                                   
  

    
                            
                                       
          
                               
  

    
                            
                                       
          
                               
  

    
                 
                      
             
                     
                   
          
                                         
                                      
        
                                     
                                           
  

  

  
                                        

                                        

           
                             
                    
                         

                                      
                                
          
                 
  

           
                             
               
                         
                   
                 
                         

                          
                                         
                                         
          
                                            
  
  

  
                                              

                                           

                                        
                                               
                                                 
                                                 

                                                   
                                                 
                                                   

             
                                       
                                      
                                         


                                   
                                          
                                            
                                             
                                             
                                             

          
                              
                                           
                                           
                                            
            

                             

         
                                           
                 

    
                           
                            
      
      
          
 
  

                       

                           
          
                                                          
  

                                     
          
  
                                   
                                                                      
                     
                                   
                                                                      
                     
                                   
                                                                     
                     
                                   
                                                                     
                     
                                   
                    
                                                                       
                                   
                                                                      
                      
  

    
                               
                                
         
      
          
 
  
          
  

  
                                

    
                                                   
                                                
                                                         
                                   
       
        
         
          
 
  

    
                                                     
                                                
                                                         
                                   
        
         
          
 
  
  