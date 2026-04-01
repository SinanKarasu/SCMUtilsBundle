                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; The following give us dual bases 
;;; Basis objects have a dimension, a basis, a dual basis.


;;; coordinate bases

(define (coordinate-basis? x)
  (and (pair? x)
       (eq? (car x) '*coordinate-basis*)))

(define (coordinate-system->basis coordinate-system)
  (list '*coordinate-basis*
	(coordinate-system->vector-basis coordinate-system)
	(coordinate-system->1form-basis coordinate-system)
	(coordinate-system 'dimension)
	coordinate-system))

(define (basis->coordinate-system x)
  (assert (coordinate-basis? x) "Not a coordinate basis")
  (list-ref x 4))


;;; general bases

(define (basis? x)
  (or (coordinate-basis? x)
      (and (pair? x)
	   (eq? (car x) '*basis*))))

(define (make-basis vector-basis |1form-basis|)
  (let ((n (length (s:fringe vector-basis))))
    (assert (fix:= n (length (s:fringe |1form-basis|))))
    (list '*basis* vector-basis |1form-basis| n)))

(define (basis->vector-basis x)
  (assert (basis? x) "Not a basis")
  (cadr x))

(define (basis->1form-basis x)
  (assert (basis? x) "Not a basis")
  (caddr x))

(define (basis->dimension x)
  (assert (basis? x) "Not a basis")
  (cadddr x))

;;; sigma (proc e_i w^i)
(define (contract proc basis)
  (let ((vector-basis (basis->vector-basis basis))
	(|1form-basis| (basis->1form-basis basis)))
    (s:sigma/r proc
	       vector-basis
	       |1form-basis|)))    

;;; Has a dependence on flat basis sets.  Experimental stuff kills system!

(define (vector-basis->dual vector-basis coordinate-system)
  (let* ((typical-coords (coordinate-system 'typical-coords))
	 (vector-basis-coefficient-functions
	    
                                                        
                                  
     
	  (s:map/r (lambda (basis-vector)
		     (vector-field->components basis-vector coordinate-system))
		   vector-basis)
	  )
	 (guts
	  (lambda (coords)
	    (s:transpose (compatible-shape typical-coords)
			 (s:inverse
			  (compatible-shape typical-coords)
			  (s:map (lambda (fn) (fn coords))
				 vector-basis-coefficient-functions)
			  typical-coords)
			 typical-coords)))
	 (|1form-basis-coefficient-functions|           
	  (c:generate (coordinate-system 'dimension)
		      'up
		      (lambda (i)
			(compose (component i) guts))))
	 (|1form-basis|
	  (s:map/r (lambda (|1form-basis-coefficient-function|)
		     (components->1form-field |1form-basis-coefficient-function|
					      coordinate-system))
		   |1form-basis-coefficient-functions|)))
    |1form-basis|))

  
                                                   

          
                           
                                                   
                                                    
                 

          
                           
                                                   
                                                    
                 

             
                                                 

                          
                              
                            
          
                          
  
  

(define make-constant-vector-field (lambda (basis m0) (lambda (v) (lambda (f)
  (let ((vector-basis (basis->vector-basis basis))
	(|1form-basis| (basis->1form-basis basis)))
    (* (vector-basis f)
       (s:map/r (lambda (|1fb|) (lambda (m) ((|1fb| v) m0)))
		|1form-basis|)))))))

;;; Change of basis: The Jacobian is a structure of manifold
;;; functions.  The outer index is the from-basis index, so this
;;; structure can be multiplied by tuple of component functions of a
;;; vector field relative to the from basis to get component functions
;;; for a vector field in the to basis.

(define (Jacobian to-basis from-basis)
  (s:map/r (basis->1form-basis to-basis)
	   (basis->vector-basis from-basis)))

  
                                            

           
                                           
                                    
                                              
          

                                          
   
                                                 
                                     
                                                    
                               
  