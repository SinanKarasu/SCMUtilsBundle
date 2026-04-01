                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;     Finite Impulse Response (FIR) filters

(define (make-fir-filter coefficients)
  (let ((buffer
         (make-circular-list (length coefficients) 0)))
    (define (the-filter datum)
      (set! buffer (cdr buffer))        ; Rotate buffer
      (set-car! buffer datum)           ; Collect datum
      (let lp ((coeffs coefficients)
               (data buffer)
               (sum 0.0))
        (if (null? coeffs)
            sum
            (lp (cdr coeffs)
                (cdr data)
                (+ sum (* (car coeffs) (car data)))))))
    the-filter))

  
                                    

                                                 

           
                                   

                          

  
        
                    
                            
                                    
                                    
                                    
                                    
                                    
                                    
                                     
  
        

;;; Computing the coefficients 

;;; Number of taps (= buffer-size = #multiplies/sample)
;;;  f_t = transition bandwidth 
;;;        (difference between passband 
;;;          and stopband frequencies)
;;;  f_s = sampling frequency
;;;  delta_1 = passband ripple
;;;  delta_2 = stopband ripple
;;; This estimate is from ARRL Handbook section 10.5

(define (number-of-required-taps f_t f_s delta_1 delta_2) 
  (- 1 (/ (- (* 10 (log10 (* delta_1 delta_2))) 15)
          (* 14 (/ f_t f_s)))))
  
                           
                           
                            
                                          
                                           

                                                      
                          
                                 
  

;;; For a Brick-Wall filter (rectangular) the
;;; impulse response is the sinc function.  The
;;; coefficients depends on the half-bandwidth and
;;; the sampling rate

(define (brick-wall delta-f f_s)
  (let ((b (/ delta-f f_s)))
    (define (nth-coefficient n)
      (/ (sin (* :2pi b n))
         (* :2pi b n)))
    nth-coefficient)))

;;; So here are the coefficients for a nice
;;; Hanning-windowed symmetrical low-pass filters.
;;; This program works only for even numbers 
;;; of taps, probably best for powers of two.

(define (hanning-filter delta-f f_s)
  ;; 2x to get coeffs on both sides of zero
  (let ((b (* 2 (/ delta-f f_s))))
    (define (the-filter n-taps)
      (let ((brick-wall-coeffs 
             (map (lambda (i)
                    (let ((theta (* :pi (+ i 1/2) b)))
                      (/ (sin theta) theta)))
                  (iota (/ n-taps 2))))
            (hann-coeffs
             (map (lambda (i)
                    (let ((phi (* :pi (+ i 1/2))))
                      (/ (+ 1 (cos phi)) 2)))
                  (iota (/ n-taps 2)))))
        (let ((filter-coeffs
               (map * brick-wall-coeffs hann-coeffs)))
          (append (reverse filter-coeffs) filter-coeffs))))
    the-filter))

  
                

                                     
                    
                    
                    
                   
                   
                   
                   
                   
                   
                   
                   
                   
                   
                    
                    
                     
  
