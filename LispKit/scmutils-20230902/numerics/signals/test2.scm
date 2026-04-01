                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Demonstration of DSB Amplitude Modulation

(make-scope 7)

(define fmod
  (sigfun:make (general-bump -1/2 0 1/2)
	       (sigfun:make-span -10 10)))

(plot-trace 1 (magnitude fmod) #t)
;Value: (1 (-10. 10. 0. 1.))

(define tmod
  (signal->time-function (frequency-function->signal fmod)))

(plot-trace 2 (real-part tmod) #t)
;Value: (2 (-25.6 25.6 -1.1402029382176215e-2 .38381726398295835))

(plot-trace 3 (imag-part tmod) #t)
;Value 124: (3 (-25.6 25.6 0. 0.))
;;; Actually we get some roundoff here
;;; We get the pretty picture if we
;;; set heuristic-rounding-tiny to 1e-12

(define tcarrier  
  (sigfun:make (lambda (t) (cos (* 10 t)))
	       (sigfun:span tmod)))

(plot-trace 4 tcarrier)
;Value: (4 (-25.6 25.6 -.9999902731420214 1.))

(define fcarrier
  (signal->frequency-function (time-function->signal tcarrier)))

(plot-trace 5 (magnitude fcarrier))
;Value: (5 (-10. 10. 1.2756984956419672e-2 16.75378514012112))

(define tmodcarrier (* tmod tcarrier))

(plot-trace 6 (real-part tmodcarrier))
;Value: (6 (-25.6 25.6 -.7894410066332435 .9833808129167028))

(define fmodcarrier
  (signal->frequency-function (time-function->signal tmodcarrier)))

(plot-trace 7 fmodcarrier)
;Value: (7 (-10. 10. -6.33107267778147e-9 .4999094037156))

(flush-scope)

