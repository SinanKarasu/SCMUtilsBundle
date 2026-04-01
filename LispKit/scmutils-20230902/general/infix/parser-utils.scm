                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

;;; Utility

(define whitespace
  (list #\space #\tab #\newline #\return #\page))

(define (chars->symbol chars)
  (string->symbol (list->string chars)))

(define stops
  (append (string->list ";()^*/+-,<>=:")
	  whitespace))

(define numerals (string->list ".0123456789"))


(define (read-until chars stops)
  (let lp ((chars chars) (matched '()))
    (if (or (null? chars) (memq (car chars) stops))
        (cons (reverse matched) chars)
        (lp (cdr chars) (cons (car chars) matched)))))


(define (make-matcher n add? minus? include-end?)
  (lambda (input)
    (let lp ((input input) (n n) (matched '()))
      (cond ((and (not (null? matched))
		  (<= n 0))
	     (if include-end?
		 (cons (reverse matched) input)
		 (cons* (reverse (cdr matched))
			(car matched)
			input)))
	    ((null? input)
	     (cons (reverse matched) input))
	    (else
	     (let ((n
		    (cond ((add? (car input)) (+ n 1))
			  ((minus? (car input)) (- n 1))
			  (else n))))
	       (lp (cdr input)
		   n
		   (cons (car input) matched))))))))

(define match-paren-chars
  (make-matcher 0
		(lambda (c) (eq? #\( c))
		(lambda (c) (eq? #\) c))
		#t))

