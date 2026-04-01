                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; nabla_X V  =  covariant derivative of V wrt X
;;;   V is a vector field, X is a vector field

;;; More complete covariant derivative procedure

(define-optionals* (covariant-derivative Cartan (map scmutils:default-object))
  (cond ((default-object? map)
         (covariant-derivative-ordinary Cartan))
        (else
         (covariant-derivative-ordinary
          (let ((basis (basis->basis-over-map map (Cartan->basis Cartan)))
                (Cartan-forms
                 (s:map/r (form-field->form-field-over-map map)
                          (Cartan->forms Cartan))))
            (make-Cartan (compose Cartan-forms (differential map))
			 basis))))))

;; (define (covariant-derivative Cartan #!optional map)
;;   (cond ((default-object? map)
;; 	 (covariant-derivative-ordinary Cartan))
;; 	(else
;; 	 (covariant-derivative-ordinary
;; 	  (Cartan->Cartan-over-map Cartan map)))))

(define (covariant-derivative-ordinary Cartan)
  (assert (Cartan? Cartan))
  (lambda (X)
    (letrec ((nabla_X
              (lambda (V)
                (cond ((vector-field? V)
                       (((covariant-derivative-vector Cartan) X) V))
                      ((form-field? V)
                       (((covariant-derivative-form Cartan) X) V))
                      ((has-argument-types? V)
                       (((covariant-derivative-argument-types Cartan) X) V))
                      ((function? V)
                       (((covariant-derivative-function Cartan) X) V))
                      ((structure? V)
                       (s:map/r nabla_X V))
                      (else
                       (error "Bad input -- covariant-derivative"))))))
      (make-operator nabla_X `(nabla ,(diffop-name X))))))

(define covariant-derivative-function (lambda (Cartan) (lambda (X) (lambda (f) (lambda (. args)
  (let ((types
	 (map (lambda (arg)
		(cond ((vector-field? arg) vector-field?)
		      ((|1form-field?| arg) |1form-field?|)
		      ((manifold-point? arg) manifold-point?)
		      (else #f)))
	      args)))
    (cond ((and (fix:= (length types) 1)
		(eq? (car types) manifold-point?))
	   ;; [scmutils-lispkit] stripped MIT declare form
	   ((X f) (car args)))
	  ((any (lambda (type)
		  (not (or (eq? type vector-field?)
			   (eq? type |1form-field?|))))
		types)
	   (error "Bad function or arguments to covariant derivative"))
	  (else
	   ;; [scmutils-lispkit] stripped MIT declare form
	   (apply (((covariant-derivative-argument-types Cartan) X) f)
		  args)))))))))

(define (covariant-derivative-vector Cartan)
  (let ((basis (Cartan->basis Cartan))
        (Cartan-forms (Cartan->forms Cartan)))
    (let ((vector-basis (basis->vector-basis basis))
          (|1form-basis| (basis->1form-basis basis)))
      (lambda (V)
	(let ((CV (Cartan-forms V)))
	  (lambda (U)
	    (let ((u-components (|1form-basis| U)))
	      (let ((deriv-components
		     (+ (V u-components)
			(* CV u-components))))
		(define (the-derivative f)
		  (* (vector-basis f) deriv-components))
		(procedure->vector-field the-derivative
		  `((nabla ,(diffop-name V))
		    ,(diffop-name U)))))))))))	  

(define covariant-derivative-form (lambda (Cartan) (lambda (V) (lambda (tau)
  (let ((k (get-rank tau))
	(nabla_V ((covariant-derivative-vector Cartan) V)))
    (procedure->nform-field
     (lambda vectors
       (assert (= k (length vectors)))
       (- (V (apply tau vectors))
	  (sigma (lambda (i)
		   (apply tau
			  (list-with-substituted-coord vectors i
				(nabla_V (list-ref vectors i)))))
		 0 (- k 1))))
     k
     `((nabla ,(diffop-name V)) ,(diffop-name tau))))))))

(define (covariant-derivative-argument-types Cartan)
  (let* ((basis (Cartan->basis Cartan))
	 (vector-basis (basis->vector-basis basis))
	 (|1form-basis| (basis->1form-basis basis))
	 (Cartan-forms (Cartan->forms Cartan)))
    (lambda (V)
      (let ((CV (Cartan-forms V)))
	(lambda (T)
	  (let ((arg-types (argument-types T)))
	    (define (the-derivative . args)
	      (assert (fix:= (length args) (length arg-types)))
	      (let ((VT
		     (let lp ((types arg-types) (args args) (targs '()) (factors '()))
		       (if (null? types)
			   (g:* (V (apply T (reverse targs)))
				(g:*:n factors))
			   (contract
			    (lambda (e w)
			      (cond ((eq? (car types) vector-field?)
				     (assert (vector-field? (car args)))
				     (lp (cdr types)
					 (cdr args)
					 (cons e targs)
					 (cons (w (car args)) factors)))
				    ((eq? (car types) |1form-field?|)
				     (assert (|1form-field?| (car args)))
				     (lp (cdr types)
					 (cdr args)
					 (cons w targs)
					 (cons ((car args) e) factors)))
				    (else (error "Bad arg types"))))
			    basis))))
		    (corrections
		     (g:+:n
		      (map (lambda (type i)
			     (cond ((eq? type |1form-field?|) ;positive
				    (g:*
				      (g:* (s:map/r (lambda (e)
						      ((list-ref args i) e))
						    vector-basis)
					   CV)
				     (s:map/r
				      (lambda (w)
					(apply T (list-with-substituted-coord args i w)))
				      |1form-basis|)))
				   ((eq? type vector-field?) ;negative
				    (g:negate
				     (g:*
				      (s:map/r
				       (lambda (e)
					 (apply T (list-with-substituted-coord args i e)))
				       vector-basis)
				      (g:* CV
					  (s:map/r (lambda (w)
						     (w (list-ref args i)))
						   |1form-basis|)))))))
			   arg-types (iota (length arg-types))))))
		(g:+ VT corrections)))
	    ;; [scmutils-lispkit] stripped MIT declare form
	    the-derivative))))))

  
                                                                     
                        

                                                                          

                                                   
                                                      
                                   
                                      
                        
                        
                                        
                                       
                                      
                                 
                                                   
                                                       
       


                                                                  
                                                                    
                                                

                                                
                                            
                                        
                                                    
                                     
                                        
                                               
                                   
                                         
       
                                                              

                                                
                                            
                                        
                                                    
                                     
                                        
                                               
                                   
                                                     
                                                   
       

                    
                                                                            
                                  
                                                 
                                                 
                                                 
                                                   
                                                                
                                             
  
 
  
  

;;; also nabla V (X), where nabla V is covariant differential
;;; nabla V(X)

(define covariant-differential (lambda (Cartan) (lambda (V) (lambda (X)
  (((covariant-derivative Cartan) X) V)))))


(define (Cartan->Christoffel Cartan)
  (assert (Cartan? Cartan))
  (let ((basis (Cartan->basis Cartan))
	(Cartan-forms (Cartan->forms Cartan)))
    (make-Christoffel
     (s:map/r Cartan-forms
	      (basis->vector-basis basis))
     basis)))

(define (Christoffel->Cartan Christoffel)
  (assert (Christoffel? Christoffel))
  (let ((basis (Christoffel->basis Christoffel))
	(Christoffel-symbols
	 (Christoffel->symbols Christoffel)))
    (make-Cartan
     (* Christoffel-symbols (basis->1form-basis basis))
     basis)))

;;; Constructors and Selectors

(define (Cartan-transform cartan basis-prime)
  (let ((basis (Cartan->basis cartan)) ;; tuple of basis vectors
	(forms (Cartan->forms cartan))
	(prime-dual-basis (basis->1form-basis basis-prime))
	(prime-vector-basis (basis->vector-basis basis-prime)))
    (let ((vector-basis (basis->vector-basis basis))
	  (|1form-basis| (basis->1form-basis basis)))
      (let ((J-inv (s:map/r |1form-basis| prime-vector-basis))
	    (J (s:map/r prime-dual-basis vector-basis)))
	(let ((omega-prime-forms
	       (procedure->1form-field
		(lambda (u)
		  (+ (* J (u J-inv))
		     (* J (* (forms u) J-inv)))))))
	  (make-Cartan omega-prime-forms basis-prime))))))

(define (symmetrize-Christoffel G)
  (let ((s (Christoffel->symbols G)))
    (make-Christoffel
     (* 1/2 (+ s (s:transpose-outer s)))
     (Christoffel->basis G))))

(define (symmetrize-Cartan Cartan)
  (Christoffel->Cartan
   (symmetrize-Christoffel
    (Cartan->Christoffel Cartan))))

(define (make-Cartan forms basis)
  (list '*Cartan* forms basis))

(define (Cartan? thing)
  (and (pair? thing)
       (eq? (car thing) '*Cartan*)))

(define (Cartan->forms thing) (cadr thing))

(define (Cartan->basis thing) (caddr thing))


(define (make-Christoffel symbols basis)
  (list '*Christoffel* symbols basis))

(define (Christoffel? thing)
  (and (pair? thing)
       (eq? (car thing) '*Christoffel*)))

(define (Christoffel->symbols thing) (cadr thing))

(define (Christoffel->basis thing) (caddr thing))

  
                                 

                                        

                     
                                     
                     
                                    

                    
                            
                  
                       
                       
        
                       
                         
            
        
         
                              
                 
                       
                  
                       
                 
                       
                    
       
                 
                                  

                       
          
                                                  
                                                   
  

                                              

                                    

                                                            
                     
          
                                           
                                     
                                           
                                      
  

                           
                                                      
                     
          
                                                  
                                                   
  

                                                                
             

                                     
                          
                                                          
                                    
                                    
                                          
                     

          
 
  

                          

                                     
                                          

                                            
                                            
                                                 

                                                         
                                                           

                           
                   
                               
                               
                                
                               
                                  
                  

                      
                                            


                            
                   
                               
                               
                                   
                                  
                                      
                   

                       
                                             


    
                                             
                                               
       
      
     
                           
          
 
  

    
                                              
                              
                                                           
       
      
     
                 
          
 
  

                                            

                                            

                                        
                                              
                     
          
                                     
                                     
                                     
                                     
                                     
                                     
                                     
                                     
                                            
                                            
                                            
                                             
  

  

  
                                     
                                                      

                                          
                                                        

                                     
                                            
                                       
                                              
                                           

                        
                   
                               
                               
                  
                        
                    
               

                         
                   
                               
                               
                     
                           
                        
                

                   
                                         

                    
                                          

                                    

                                            

    
                                        
          
      
     
      
          
               
  
                                                

    
                                         
          
      
     
      
          
               
  
  

  
                                              

                                            
                                            

    
                                          
                                     
       
      
     
      
          
 
  

                                             
                                             

    
                                          
                                     
       
      
     
      
          
 
  

  

;;; Over a map

(define (Cartan->Cartan-over-map Cartan map)
  (let ((basis (basis->basis-over-map map (Cartan->basis Cartan)))
        (Cartan-forms
         (s:map/r (form-field->form-field-over-map map)
                  (Cartan->forms Cartan))))
    (make-Cartan Cartan-forms basis)))

;; (define (Cartan->Cartan-over-map Cartan map)
;;   (let ((basis (basis->basis-over-map map (Cartan->basis Cartan)))
;; 	(Cartan-forms
;; 	 (s:map/r (form-field->form-field-over-map map)
;; 		  (Cartan->forms Cartan))))
;;     (make-Cartan (compose Cartan-forms (differential map)) basis)))

  
                                       
                 
                                                  
                                             
                                    
                                                             

              
                   
                                     
                               
                                             
                                            
                                                             
                    


                  
                               
                                        
                                        
                                      

                        
                                                     

         
                                 
                                      
                                          
                                      
                                           
                                           

                                                   

    
          
                 
           
                                                        
              
          
                                      
                                         
          
   
                                                                      
                 
                                                                       
                                                                        
                  
  

                     

    
         
                 
           
                                                       
      
                                         
                                    
                                         

          
   
                                                                
                           
                                                                        
                           
  
  

  
                     

                                     

                    
                            
                  
                       
                       
        
                       
                         
            

         
                              
                 
                       
                  
                       
                 
                       
                    


          
                                                          

                  
                             
                                        
                                        
                                      

                        
                                   
                                        

         
                                 
                                      
                                          
                                      
                                           
                                           


    
         
                 
           
                                                                  
      
          
                                    
                                         
          
   
                                                             
                                                             
                                                            
                                                            
               
                                                             
                                                             
                                                            
                                                            
                
  

    
         
                 
           
                                                                  
      
                                         
                                    
                                         
          
   
                                                               
                                                                   
                                                                   
                                                              
                           
                                                               
                                                                   
                                                                   
                                                              
                           
  

  

  
                                             

                                                  
                                      

                              
                                                

                                                               

                                                      
 
              
                   
                                     
                               
                               
                                     
                                               
                   

                                                    
                                        
                                
                             
                                          
                
            
      
                                                  
                                     
                               
                    
                                
                               
          
            
                            
                       
                        
                                   
                               
                          
                         
                        
                                  
  

                                                          
                                                           
                  

                     
                    
                   
                  
                          

  
                                                                     
                                                         

                                                                     
                           

         
                              
                           
                

                                                                     
                                                                    

                                                             
  


         
                              
                                         
                           
                

               
                               

                                   
                                    
                             
          
          
     
                          
                                                                
                                                     
                                                                     
  


                                                                     
                                                                 
                                                                
                           

                                                                      
              
  

  
                                                   

                                           
                                                            

                                                 
                                                              

                                

                                         
          
          
  
                                                

                                             
          
                                                    
                                             
      
  
                                                   
           

                                            
          
                                       
  
                                                            

                                             
          
                                                    
                                             
      
  
                                                   

                                            
          
                                       
  
                                                            

                                                 
          
                          
  
                                                  

                                                
          
                                                    
  
                                                                     

                                            
  

  
                                                                
                                                             
                                                                     
                                                                     
                        

                    
                            
                  
                       
                       
        
                       
                         
            
        
         
                              
                 
                       
                  
                       
                 
                       
                    

                                            

                                            

                           

           
                           

                                                 


                                     

                                      
                                  
                                         

                                
                                  

                                                               

                           
                                               

                                   
                                                    
                                            
                                  
                     
                                   

                     
                                 
                                  
                    
           
                                     
                       

                  
                   

                                    

                     
                         
                                          

                    
                                          
                                         
                                   

                 

                                             

                                     

                                      
                                  
                                         

                                
                                  

                                                               

                           
                                               

                                   
                                                    
                                            
                                  
                     
                                   

                                    

                     
               
                
                              
              

                    
                                          
                                         
                                   

                 

                              
                       
                                              
                                          
                                                
 

                              
                       
                                               
                                          
                                                
 

                              
                       
                                              
                                           
                                                
 

                              
                       
                                               
                                           
                                                
 
            
  

  
                     

                    
                            
                  
                       
                       
        
                       
                         
            
        
         
                              
                 
                       
                  
                       
                 
                       
                    

                                            

                                            

                                                   

                           

           
                           

                                                 

                               
                        
                                              
                                           
                                 
                           
                          
 


                                               

                                            

                               
                        
                                              
                                           
                                            
                                        
                                            
 

                               
                        
                                               
                                           
                                            
                                        
                                            
 
  

(define geodesic-equation (lambda (source-coordsys target-coordsys Cartan-on-target) (lambda (gamma) (lambda (source-m)
  (assert (= (coordinate-system-dimension source-coordsys) 1))
  (let ((e (coordinate-system->vector-basis source-coordsys)))
    (((((covariant-derivative Cartan-on-target gamma)
	e)
       ((differential gamma) e))
      (chart target-coordsys))
     source-m))))))

  
                                                                       
                                                      
                            
  
   
                                                                   
                                                                         
                                                                         
                                                                   
                            
                                                                   
                                                                         
                                                                         
                                                                   
                             
  


                                      
                                                  
                                                           
                                 
                                                                      
                                                           
                                   
  
        
  
  

(define parallel-transport-equation (lambda (source-coordsys target-coordsys Cartan-on-target) (lambda (gamma) (lambda (vector-over-gamma) (lambda (source-m)
  (assert (= (coordinate-system-dimension source-coordsys) 1))
  (let ((e (coordinate-system->vector-basis source-coordsys)))
    (((((covariant-derivative Cartan-on-target gamma)
	e)				;d/dt
       vector-over-gamma)
      (chart target-coordsys))
     source-m)))))))

  
                                       
                    
                                                  
                                                
                
                                          

              
                   
                                     
                               
                               
                                     
                        
                   
               
             

             
                               
                                 
                                 
                           


                        
                                         


         
                                 
                                       
                                      
                                       
                                       
                                           

                     
                               

                               
                                             
         
    
                            

  
   
                                                                            
                                                                
                                                                 
                 
  
  
