                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Antenna tuner.  
;;;    Goal is to match antenna resistance Ra
;;;    to output of transmitter.  

;;; Primary circuit is series Cp and Lp, 
;;; Secondary circuit is parallel Ca, La, and Ra

(define (Input Cp Lp M La Ca Ra) 
  (series (terminate (mutual-inductor Lp M La)
                     (parallel (capacitor Ca)
                               (resistor Ra)))
          (capacitor Cp)))


(define Z_in
  (impedance (Input 'C_p 'L_p 'M 'L_a 'C_a 'R_a) ))

(Z_in 's)
  
                                              
                                                
                                                
                                                
                                                
                                                
                                                
                                                
                                    
                            
                       
  
;;; Sensible... 
;;;   s->0 => Z->infinity by C_p
;;;   s->infinity => Z-> infinity by L_p

;;; Coefficient of coupling k=M/sqrt(Lp*La),
;;;  so M=k*sqrt(Lp*La).  Assume k~1/2.

(define (Mk L1 L2 k)
  (* k (sqrt (* L1 L2))))

;;; So

(define (Z_in Cp Lp k La Ca Ra) 
  (impedance
   (Input Cp Lp (Mk Lp La k) La Ca Ra)))

((Z_in 'C_p 'L_p 'k 'L_a 'C_a 'R_a) 's)
  
                                                      
                                        
                                              
                                
                                
                                
               
          
                                    
                            
                     
  

;;; Note that for k=0 this is just a series resonant circuit
;;; on the primary side, as expected:

'(/ (+ (* C_a C_p L_a L_p R_a (expt s 4))
       (* C_p L_a L_p (expt s 3))
       (* C_a L_a R_a (expt s 2))
       (* C_p L_p R_a (expt s 2))
       (* L_a s)
       R_a)
    (+ (* C_a C_p L_a R_a (expt s 3))
       (* C_p L_a (expt s 2))
       (* C_p R_a s)))
  
                                          
  

(define (f L C)
  (/ 1 (* :2pi (sqrt (* L C)))))

;;; Let's resonate Ca with La-M and Cp with Lp-M at 
;;;   frequency of operation, f.

(define winR #f)
(define winI #f)

(define (mag Cp Lp k La Ca Ra)
  ;(set! winR (frame 40e6 70e6 0 +100))
  ;(set! winI (frame 40e6 70e6 -100 +100))
  ;(graphics-clear winR)
  ;(graphics-clear winI)
  (plot-function winR
                 (lambda (f)
                   ((real-part (Z_in Cp Lp k La Ca Ra))
                    (* :2pi +i f)))
                 40e6 70e6 10000)
  (plot-function winI
                 (lambda (f)
                   ((imag-part (Z_in Cp Lp k La Ca Ra))
                    (* :2pi +i f)))
                 40e6 70e6 10000)
  )


(pointer-coordinates winR list)

(pointer-coordinates winI list)

(mag 20e-12 .7e-6 .5 1e-6 10e-12 280.)

(mag 18e-12 .7e-6 .5 1e-6 10e-12 280.)

(f 18e-12 .7e-6)
                       

(f 1e-6 10e-12)
                       


(define (gnuplotR Cp Lp k La Ca Ra)
  (gnuplot (lambda (f)
             ((real-part (Z_in Cp Lp k La Ca Ra))
              (* :2pi +i f)))
           40e6 70e6 1e4))


(gnuplotR 18e-12 .7e-6 .5 1e-6 10e-12 280.)


(define (gnuplotI Cp Lp k La Ca Ra)
  (gnuplot (lambda (f)
             ((imag-part (Z_in Cp Lp k La Ca Ra))
              (* :2pi +i f)))
           40e6 70e6 1e4))

(gnuplotI 18e-12 .7e-6 .5 1e-6 10e-12 280.)


;;; Air core inductor formula:
;;; From https://www.allaboutcircuits.com/textbook/reference/chpt-1/inductor-sizing-equation/

  
                                                           

                          
                              
                           

                       
                        
  

;;; if diameter rather than radius

(define (inductance n d l)
  (/ (* (square n) (square d))
     (+ (* 18 d) (* 40 l))))

;;; So, on a 1 inch form I can get 1 uH with 10 turns 
;;;  spread to two inches.

(inductance 10 1.0 2.0)
                        

;;; Also, can get it with 8 turns.  I have this one.

(inductance 8 .9 .9)
                      


;;; Can make the .7 uH inductance with 8 turns

(inductance 8 .73 .9)
                       

(inductance 8 .74 .9)
                       

