                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Given a list of vectors, produce an orthogonal list that spans the same space.

(define normalize (opt*-lambda ((metric scmutils:default-object)) (lambda (v)
  (if (default-object? metric)
      (set! metric euclidean-metric))
  (/ v (sqrt (metric v v))))))

(define-optionals* (gram-schmidt vects (metric scmutils:default-object))
  (if (default-object? metric)
      (set! metric euclidean-metric))
  (let lp ((to-go (cdr vects)) (done (list (car vects))))
    (if (null? to-go)
	done
	(let ((a (car to-go)))
	  (let ((b (- a
		      (apply +
			     (map (lambda (b)
				    (* (/ (metric a b) (metric b b)) b))
				  done)))))
	    (if (zero? b)
		'dependent
		(lp (cdr to-go)
		    (cons b
			  done))))))))

(define (euclidean-metric v1 v2)
  (s:dot-product v1 v2))

(define lorentz-metric (lambda (c) (lambda (v1 v2)
  (assert (and (structure? v1)
	       (structure? v2)
	       (eq? (s:type v1) (s:type v2))
	       (= (s:dimension v1) 4)
	       (= (s:dimension v2) 4)))
  (- (+ (* (ref v1 1) (ref v2 1))
	(* (ref v1 2) (ref v2 2))
	(* (ref v1 3) (ref v2 3)))
     (* c c (ref v1 0) (ref v2 0))))))

(define structure->metric (lambda (m) (lambda (v1 v2)
  (* v1 (* m v2)))))

(define matrix->metric (lambda (m) (lambda (v1 v2)
  (assert (vector? v1) (vector v2))
  (matrix-ref (* (vector->row-matrix v1)
		 m
		 (vector->column-matrix v2))
	      0 0))))




