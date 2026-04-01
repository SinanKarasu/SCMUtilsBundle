                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (poly->roots given-poly)
  (let ((n (poly:degree given-poly))
	(m (poly:lowest-order given-poly)))
    (cond ((fix:< n 1) '())
          ((fix:= m 0)
           (poly:search-for-roots given-poly '()))
	  (else ; m factors of the indeterminate to be removed.
	   (let* ((zero-roots (make-list m 0))
                  (other-roots
                   (poly:search-for-roots
                    (poly:divide given-poly ;deflate
                                 (poly:expt poly:identity m)
                                 (lambda (q r) q))
                    zero-roots)))
             (assert (fix:= (+ (length other-roots) m) n))
             (append zero-roots other-roots))))))
                            
(define (poly:search-for-roots kernel-poly known-roots)
  (define (slp poly roots)
    (if (fix:< (poly:degree poly) 1)
        roots
        (let ((found-root (poly:find-root poly)))
          (cond ((and (real-polynomial? poly) ;complex-conjugate pair of roots
                      (obviously-complex? found-root))
                 (let* ((other-root (conjugate found-root))
                        (new-roots (list found-root other-root))
                        (factor (ensure-real (roots->poly new-roots))))
                   (with-multiplicity poly
                                      factor
                                      (poly->roots factor)
                                      roots)))
                (else                   ; single root
                 (let* ((new-roots (list found-root))
                        (factor (roots->poly new-roots)))
                   (with-multiplicity poly factor new-roots roots)))))))
  (define (with-multiplicity poly factor new-roots roots)
    (let mlp ((poly poly) (mult 0))
      (poly:divide poly factor
                   (lambda (q r)
                     (if (poly:small? r)
                         (mlp q (+ mult 1))
                         (slp poly
                              (append-mult new-roots
                                           mult
                                           roots)))))))
  (slp kernel-poly known-roots))

(define (poly:find-root poly)
  (root-searcher poly))
          

(define (poly:small? p)
  (and (number? p) (< (magnitude p) 1e-10)))

(define (real-polynomial? p)
  (every (lambda (coeff)
           (zero? (imag-part coeff)))
         (poly/coefficients p)))

(define (append-mult lst1 n lst2)
  (if (fix:= n 0)
      lst2
      (append-mult lst1
                   (fix:- n 1)
                   (append lst1 lst2))))