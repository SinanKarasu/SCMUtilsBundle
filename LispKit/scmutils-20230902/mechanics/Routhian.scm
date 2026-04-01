                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

  

              

                            

                                                   
                                    

                                                          

                                                                  
                               


  

(define Lagrangian->Routhian (lambda (Lagrangian) (lambda (R-state)
  (let ((t (time R-state))
	(q (coordinate R-state))
	(vp (ref R-state 2)))
    (let ((x (ref q 0))
	  (y (ref q 1))
	  (vx (ref vp 0))
	  (py (ref vp 1)))
      (define (L vy)
	(Lagrangian (up t q (up vx vy))))
      ((Legendre-transform-procedure L) py))))))

(define Routh-equations (lambda (Routhian) (lambda (x y py) (lambda (t)
  (define (L s)
    (let ((tau (time s))
	  (q (coordinate s))
	  (v (velocity s)))
      (Routhian (up tau (up q (y tau)) (up v (py tau))))))
  (define (H s)
    (let ((tau (time s))
	  (q (coordinate s))
	  (p (momentum s)))
      (Routhian (up tau (up (x tau) q) (up ((D x) tau) p)))))
  (up
   (((Lagrange-equations L) x) t)
   (((Hamilton-equations H) y py) t)
   )))))

(define Routh-equations-bad (lambda (Routhian) (lambda (x y py) (lambda (t)
  (define (L s)
    (let ((tau (time s))
	  (q (coordinate s))
	  (v (velocity s)))
      (Routhian (up tau (up q (y t)) (up v (py t))))))
  (define (H s)
    (let ((tau (time s))
	  (q (coordinate s))
	  (p (momentum s)))
      (Routhian (up tau (up (x t) q) (up ((D x) t) p)))))
  (up
   (((Lagrange-equations L) x) t)
   (((Hamilton-equations H) y py) t)
   )))))
  
  

                             
                    
                   
                  
                       
                
                 
                  
                                  
                            
                          
                          
                   

                                                 
                                      
                        
                        
                          
                   
                              
    

                       
                                                    
                           
                           
                             
         

   
                                                                       
      
                                       
                                                    
           

                      
                    
                   
                  
                       
                
                 
                  
                                 
                           
                         
                              

                       
                                           
                                                        
                                                        
                                                             
         
   
                                                       
                                                        
    
   
                                         
                                          
                                    
                                
        

  

(define Routhian->acceleration-bad (lambda (R) (lambda (s)
  (let ((P ((partial 2 0) R))
	(F ((partial 1 0) R)))
    (* (s:inverse (ref s 2 0) (((partial 2 0) P) s) (ref s 2 0))
       ((- F 
	   (+ ((partial 0) P)
	      (* ((partial 1 0) P) (component 2 0)))) s))))))

                                              
                                      
                             
                       
                                                                
             
                      
                                            
                                              
                                                 
          
      

  

(define Routhian->acceleration (opt*-lambda (R (dissipation-function scmutils:default-object)) (lambda (s)
  (if (default-object? dissipation-function)
      (let ((minus-P ((partial 2 0) R))
	    (minus-F (((partial 1 0) R) s))
	    (vy (((partial 2 1) R) s))
	    (pyd ((* -1 ((partial 1 1) R)) s)))
	(* (s:inverse (ref s 2 0) (((partial 2 0) minus-P) s) (ref s 2 0))
	   (- minus-F 
	      (+ (((partial 0) minus-P) s)
		 (* (((partial 1 0) minus-P) s) ((component 2 0) s))
		 (* (((partial 1 1) minus-P) s) vy)
		 (* (((partial 2 1) minus-P) s) pyd)
		 ))))
      (let ((minus-P ((partial 2 0) R))
	    (minus-F (((partial 1 0) R) s))
	    (vy (((partial 2 1) R) s)))
	(let ((minus-F0 (((partial 2 0) dissipation-function)
			 (up (time s)
			     (coordinate s)
			     (up (ref s 2 0) vy))))
	      (minus-F1 (((partial 2 1) dissipation-function)
			 (up (time s)
			     (coordinate s)
			     (up (ref s 2 0) vy)))))
	  (let ((pyd (- ((* -1 ((partial 1 1) R)) s) minus-F1)))
	    (* (s:inverse (ref s 2 0) (((partial 2 0) minus-P) s) (ref s 2 0))
	       (+ (- minus-F 
		     (+ (((partial 0) minus-P) s)
			(* (((partial 1 0) minus-P) s) ((component 2 0) s))
			(* (((partial 1 1) minus-P) s) vy)
			(* (((partial 2 1) minus-P) s) pyd)
			))
		  minus-F0)))))))))

  

                            
                                          
           
                                
                                         
                                        

      

  

                                       

                                      
                                         
               
           
       
               
                          
      
           
                                  


                                                
                                                                      
                                            
                                             
            
        
           
                   
                              
          
               
                                     
                                                                  
            
        
           
                   
                              
          
               
                                    
                                         
                 
                       
                                                 
           

  

(define Routhian->state-derivative (opt*-lambda (R (dissipation-function scmutils:default-object)) (lambda (s)
  (let ((minus-P ((partial 2 0) R))
	(minus-F (((partial 1 0) R) s))
	(vx (ref s 2 0))
	(vy (((partial 2 1) R) s)))
    (if (default-object? dissipation-function)
	(let ((pyd (- (((partial 1 1) R) s))))
	  (up 1
	      (up vx vy)
	      (up
	       (* (s:inverse vx (((partial 2 0) minus-P) s) vx)
		  (- minus-F 
		     (+ (((partial 0) minus-P) s)
			(* (((partial 1 0) minus-P) s) vx)
			(* (((partial 1 1) minus-P) s) vy)
			(* (((partial 2 1) minus-P) s) pyd)
			)))
	       pyd)))
	(let ((minus-F0 (((partial 2 0) dissipation-function)
			 (up (time s) (coordinate s) (up vx vy))))
	      (minus-F1 (((partial 2 1) dissipation-function)
			 (up (time s) (coordinate s) (up vx vy)))))
	  (let ((pyd (- ((* -1 ((partial 1 1) R)) s) minus-F1)))
	    (up 1
		(up vx vy)
		(up
		 (* (s:inverse vx (((partial 2 0) minus-P) s) vx)
		    (+ (- minus-F 
			  (+ (((partial 0) minus-P) s)
			     (* (((partial 1 0) minus-P) s) vx)
			     (* (((partial 1 1) minus-P) s) vy)
			     (* (((partial 2 1) minus-P) s) pyd)
			     ))
		       minus-F0))
		 pyd)))))))))


  

                                
                                          
           
                                
                                         

   
  
                 
                              
                                             
                                     

  

  

                                  

                           
                                 
                                        
                                          

                                
                                         
                              
           
                                
                                         
   
  
                                           
    
                                                   
                                                    
                                               
                                                  

   

  


(define Lagrangian-state->Routhian-state (lambda (L) (lambda (s)
  (let ((t (time s))
	(q (coordinate s))
	(v (velocity s)))
    (let ((vx (ref v 0)))
      (let ((py (ref (((partial 2) L) s) 1)))
	(up t
	    q
	    (up vx py))))))))

(define Routhian-state->Lagrangian-state (lambda (R) (lambda (s)
  (let ((t (time s))
	(q (coordinate s))
	(v (velocity s)))
    (let ((vx (ref v 0)))
      (let ((vy (ref (((partial 2) R) s) 1)))
	(up t
	    q
	    (up vx vy))))))))

                                 

                       
                    
                   
                  
                         
                  
                 
                  
                                  
                            
                 

                          
                
                      
                                                    
           
                                
                                         
                           
                           
                            
                              
                               


                       
                            
           
                      
                                                     
                                                        
                                                        
                                                             
         
   
      
                                  
                                                                      
                                  
                                                                       
    
   
                                          
                                           
       
                                                                            
                                                                               
  
