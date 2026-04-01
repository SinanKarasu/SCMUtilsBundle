                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;
;;; assemblies of current sticks (Haus and Melcher)
;;;
;;; JW

  

                          
                                                  

             

                                

                                              

                                        
                                    
                     
                                                    

                                   
                                                
                                          

  

(define Astick (lambda (i/4pi r0 r1) (lambda (r)
  (let ((a (- r1 r0))
	(b (- r0 r))
	(c (- r1 r)))
    (let ((ahat (/ a (sqrt (square a)))))
      (* i/4pi
	 (* ahat 
	    (- (log (* 2 (+ (sqrt (square c)) (dot-product ahat c))))
	       (log (* 2 (+ (sqrt (square b)) (dot-product ahat b))))))))))))
	
(define curl-rectangular (lambda (A) (lambda (x)
  (up (- (((partial 1) (ref A 2)) x) (((partial 2) (ref A 1)) x))
      (- (((partial 2) (ref A 0)) x) (((partial 0) (ref A 2)) x))
      (- (((partial 0) (ref A 1)) x) (((partial 1) (ref A 0)) x))))))

(define div-rectangular (lambda (A) (lambda (x)
  (+ (((partial 0) (ref A 0)) x)
     (((partial 1) (ref A 1)) x)
     (((partial 2) (ref A 2)) x)))))

(define grad-rectangular (lambda (phi) (lambda (x)
  (up (((partial 0) phi) x)
      (((partial 1) phi) x)
      (((partial 2) phi) x)))))


;;; from Haus p. 322

(define Hstick (lambda (i/4pi r0 r1) (lambda (r)
  (let ((a (- r1 r0))
	(b (- r0 r))
	(c (- r1 r)))
    (let ((cxa (cross-product c a)))
      (* i/4pi
	 (/ cxa (square cxa))
	 (- (/ (dot-product a c) (sqrt (square c)))
	    (/ (dot-product a b) (sqrt (square b))))))))))

(define (with-simplifier thunk simplifier)
  (fluid-let ((simplify simplifier))
    (thunk)))

(define Hstick-parametric (lambda (p) (lambda (r)
  (let ((i/4pi (ref p 0))
	(r0 (up (ref p 1) (ref p 2) (ref p 3)))
	(r1 (up (ref p 4) (ref p 5) (ref p 6))))
    ((Hstick i/4pi r0 r1) r)))))

(define Hstick-parametric-compiled
  (with-simplifier
      (lambda () (compile-parametric 7 3 Hstick-parametric))
    expression))

(define Hstick-compiled (lambda (i/4pi r0 r1) (lambda (r)
  ((Hstick-parametric-compiled 
    (vector->list (vector-append (vector i/4pi) r0 r1)))
   r))))
  
  

                     

                                 

          
                     

                              

                     
                    

                                     

                                   

                 
                     
             

  

  

                                                                     
                                                
                         

                                                   
                                                    

                                                                           
                                                              

                                                         
                                                                 

  

;;; need derivative of mu.Hstick:

(define mu-dot-Hstick (lambda (i/4pi r0 r1) (lambda (mu r)
  (dot-product mu ((Hstick i/4pi r0 r1) r)))))

;;; derivative wrt r
(define D-mu-dot-Hstick (lambda (i/4pi r0 r1) (lambda (mu r)
  (let ((a (- r1 r0))
	(b (- r0 r))
	(c (- r1 r)))
    (let ((cxa (cross-product c a)))
      (* i/4pi
	 (+ (* (+ (/ (cross-product mu a)
		     (square cxa))
		  (/ (* 2
		      (dot-product mu cxa)
		      (cross-product a
				     (cross-product c a)))
		     (square (square cxa))))	  
	       (- (/ (dot-product a c) (sqrt (square c)))
		  (/ (dot-product a b) (sqrt (square b)))))
	    (* (/ (dot-product mu cxa) (square cxa))
	       (- (+ (/ (* -1 a) (sqrt (square c)))
		     (/ (* 2 (dot-product a c) c)
			(* 2 (expt (square c) 3/2))))
		  (+ (/ (* -1 a) (sqrt (square b)))
		     (/ (* 2 (dot-product a b) b)
			(* 2 (expt (square b) 3/2)))))))))))))

(define (D-mu-dot-Hstick-parametric p)
  (let ((i/4pi (ref p 0))
	(r0 (up (ref p 1) (ref p 2) (ref p 3)))
	(r1 (up (ref p 4) (ref p 5) (ref p 6))))
    (lambda (mu-r)
      (let ((mu (up (ref mu-r 0) (ref mu-r 1) (ref mu-r 2)))
	    (r (up (ref mu-r 3) (ref mu-r 4) (ref mu-r 5))))
	((D-mu-dot-Hstick i/4pi r0 r1) mu r)))))

(define D-mu-dot-Hstick-parametric-compiled
  (with-simplifier
      (lambda () (compile-parametric 7 6 D-mu-dot-Hstick-parametric))
    expression))

(define D-mu-dot-Hstick-compiled (lambda (i/4pi r0 r1) (lambda (mu r)
  ((D-mu-dot-Hstick-parametric-compiled 
    (vector->list (vector-append (vector i/4pi) r0 r1)))
   (vector-append mu r)))))
  

;;;----------------------------------------------------------------
;;; make assemblies of current sticks

(define make-current-stick list)
(define current-stick->i/4pi car)
(define current-stick->r0 cadr)
(define current-stick->r1 caddr)

;;; from an assembly of current sticks we want the fields A, H, B

(define current-sticks->A (lambda (current-sticks) (lambda (r)
  (apply + (map (lambda (cs) ((apply Astick cs) r))
		current-sticks)))))

(define current-sticks->H (lambda (current-sticks) (lambda (r)
  (apply + (map (lambda (cs) ((apply Hstick cs) r))
		current-sticks)))))

(define current-sticks->H-compiled (lambda (current-sticks) (lambda (r)
  (apply + (map (lambda (cs) ((apply Hstick-compiled cs) r))
		current-sticks)))))

(define (current-sticks->B current-sticks)
  (let ((mu_0 (* 4 pi 1.e-7)))
    (* mu_0
       (current-sticks->H current-sticks))))

(define (current-sticks->B-compiled current-sticks)
  (let ((mu_0 (* 4 pi 1.e-7)))
    (* mu_0
       (current-sticks->H-compiled current-sticks))))

;;; we also need the derivatives

(define current-sticks->D-mu-dot-H (lambda (current-sticks) (lambda (mu r)
  (let ((mu-r (vector-append mu r)))
    (apply + (map (lambda (cs) 
		    ((apply D-mu-dot-Hstick cs) mu r))
		  current-sticks))))))

(define current-sticks->D-mu-dot-H-compiled (lambda (current-sticks) (lambda (mu r)
  (apply + (map (lambda (cs) 
		  ((apply D-mu-dot-Hstick-compiled cs) mu r))
		current-sticks)))))

(define (current-sticks->D-mu-dot-B current-sticks)
  (let ((mu_0 (* 4 pi 1.e-7)))
    (* mu_0
       (current-sticks->D-mu-dot-H current-sticks))))

(define (current-sticks->D-mu-dot-B-compiled current-sticks)
  (let ((mu_0 (* 4 pi 1.e-7)))
    (* mu_0
       (current-sticks->D-mu-dot-H-compiled current-sticks))))

  

                   

                                                    
                                                                        
                                                                         
                                                                         
                                                                   

                       
                         
                                               
                    
                                                                                        

                                
                                              
               
                    
                           

                                         
                                              
               
                    
                           

  

(define draw-stick (lambda (win projection) (lambda (current-stick)
  (let ((r0 (current-stick->r0 current-stick))
	(r1 (current-stick->r1 current-stick)))
    (let ((xy0 (projection r0))
	  (xy1 (projection r1)))
      (plot-line win (ref xy0 0) (ref xy0 1) (ref xy1 0) (ref xy1 1)))))))

(define (projection-xy v)
  (up (ref v 0) (ref v 1)))

(define (projection-xz v)
  (up (ref v 0) (ref v 2)))

(define (projection-yz v)
  (up (ref v 1) (ref v 2)))

(define (draw-assembly win projection assembly)
  (for-each (draw-stick win projection)
	    assembly))

  

                              
                    
                                                                        
                                                                        
                                                                        

                                                                   
                     
                                                      

  

(define H-sysder (lambda (H) (lambda () (lambda (s)
  (let ((x (ref s 1)) (y (ref s 2)) (z (ref s 3)))
    (vector-append (vector 1) 
		   (H (up x y z))))))))

(define monitor-xy (lambda (win) (lambda (s)
  (plot-point win (ref s 1) (ref s 2)))))

(define monitor-xz (lambda (win) (lambda (s)
  (plot-point win (ref s 1) (ref s 3)))))

(define monitor-yz (lambda (win) (lambda (s)
  (plot-point win (ref s 2) (ref s 3)))))

(define (do-it-once win assembly monitor ic dt tfinal)
  (let ((sysder (H-sysder (current-sticks->H assembly))))
    ((evolve sysder)
     ic monitor dt tfinal 1.e-10)))

(define (do-it-many win assembly monitor v0 v1 n dt tfinal)
  (let ((dv (/ (- v1 v0) (- n 1))))
    (let loop ((ic v0) (i (- n 1)))
      (do-it-once win assembly monitor ic dt tfinal)
      (if (> i 0) (loop (+ ic dv) (- i 1))))))
	  

  

                            

                              
                    

                   
                     
                                               

                
                                           
                     
                     
       
        

                
                                           
                     
                     
                     
      
       
           

                                                
                                                                        
                                                            
                                                               
                                                                    

                                                                         
                                                                            
                                                                       
                                                                      

                                    
                                                                        
                                                                           

                                  
                    

                   
                     
                                           

                
                                       
                     
                     
                     
      
       
        

                    
                   
                     
                                           
                
                                       
                     
                       
                      
       
       
        
                   
                     
                               
                
                           
                     
                        
                       
       
       
        

                                  
                   
                     
                                           
                
                                       
                     
                        
                       
      
         
       


                
                                       
                     
                      
                     
       
        
       

  

