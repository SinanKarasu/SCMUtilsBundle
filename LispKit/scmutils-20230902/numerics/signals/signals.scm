                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Signal Language, ideas stolen from SHE (Siebert/Abelson/Sussman).
;; [scmutils-lispkit] stripped MIT declare form

;;; Signals are objects that can be specified as time functions or
;;; frequency functions.  

(define (signal? x)
  (and (pair? x)
       (eq? (car x) '*signal*)))

(define (signal:make encoding function)
  (list '*signal* encoding function))

(define (signal:encoding signal)
  (cadr signal))

(define (signal:function signal)
  (caddr signal))


(define (signal:encoded-as-frequency-function? signal)
  (eq? (signal:encoding signal) '*frequency-function*))

(define (signal:encoded-as-time-function? signal)
  (eq? (signal:encoding signal) '*time-function*))

  
                                                          
                                                                      

                                               

                                               

                                               
                                               

                                               
                                               
                                               
  

;;; To construct a signal, specify a time or frequency signal function.

(define (time-function->signal time-function)
  (assert (sigfun? time-function))
  (signal:make '*time-function* time-function))

(define (frequency-function->signal frequency-function)
  (assert (sigfun? frequency-function))
  (signal:make '*frequency-function* frequency-function))


(define (signal:->function encoding signal)
  (assert (or (eq? encoding '*time-function*)
	      (eq? encoding '*frequency-function*)))
  (assert (signal? signal))
  (cond ((eq? encoding (signal:encoding signal))
	 (signal:function signal))
	((signal:encoded-as-time-function? signal)
	 (Fourier-transform (signal:function signal)))
	((signal:encoded-as-frequency-function? signal)
	 (inverse-Fourier-transform (signal:function signal)))
	(else
	 (error "Unknown signal type" signal))))

(define (signal->frequency-function signal)
  (signal:->function '*frequency-function* signal))

(define (signal->time-function signal)
  (signal:->function '*time-function* signal))

(define signal->signal (lambda (unary-op) (lambda (sig)
  (assert (signal? sig))
  (signal:make (signal:encoding sig)
	       (unary-op (signal:function sig))))))

(define signal-domain->signal (lambda (unary-op encoding) (lambda (sig)
  (assert (signal? sig))
  (signal:make encoding
	       (unary-op (signal:->function encoding sig))))))


(define signalXsignal->signal (lambda (binary-op) (lambda (sig1 sig2)
  (assert (signal? sig1))
  (assert (signal? sig2))
  (signal:make (signal:encoding sig1)
	       (binary-op
		(signal:function sig1)
		(signal:->function (signal:encoding sig1) sig2))))))

(define signalXsignal-domain->signal (lambda (binary-op encoding) (lambda (sig1 sig2)
  (assert (signal? sig1))
  (assert (signal? sig2))
  (signal:make encoding
	       (binary-op
		(signal:->function encoding sig1)
		(signal:->function encoding sig2))))))

(define signal:negate    (signal->signal g:negate))

(define signal:time-invert
  (signal-domain->signal g:invert '*time-function*))

(define signal:frequency-invert
  (signal-domain->signal g:invert '*frequency-function*))

(define signal:+ (signalXsignal->signal g:+))
(define signal:- (signalXsignal->signal g:-))

(define (signal:scale a sig) ((signal->signal (lambda (x) (g:* a x))) sig))

(define (signal:time-shift shift sig)
  (time-function->signal
   (sigfun:shift shift (signal->time-function sig))))

(define (signal:frequency-shift shift sig)
  (frequency-function->signal
   (sigfun:shift shift (signal->frequency-function sig))))

(define signal:time-* (signalXsignal-domain->signal g:* '*time-function*))
(define signal:frequency-convolve signal:time-*)

(define signal:frequency-*
  (signalXsignal-domain->signal g:* '*frequency-function*))
(define signal:time-convolve signal:frequency-*)

(define signal:time-/
  (signalXsignal-domain->signal g:/ '*time-function*))

(define signal:frequency-/
  (signalXsignal-domain->signal g:/ '*frequency-function*))

(define (signal:reverse sig)
  (signal:make (signal:encoding sig)
	       (sigfun:reverse (signal:function sig))))

(define (signal:dual sig)
  (time-function->signal (signal->frequency-function sig)))



(assign-operation 'negate          signal:negate         signal?)

(assign-operation '+               signal:+              signal?  signal?)
(assign-operation '-               signal:-              signal?  signal?)
