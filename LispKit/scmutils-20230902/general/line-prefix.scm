                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

(define (make-line-prefix-port port prefix)
 (make-port line-prefix-port-type
            (vector port prefix #t)))

(define line-prefix-port-type
  (make-port-type
   `((write-char
      ,(lambda (port char)
	 (let ((v (port/state port)))
	   (let ((port* (vector-ref v 0)))
	     (if (vector-ref v 2)
		 (write-string (vector-ref v 1) port*))
	     (let ((n (output-port/write-char port* char)))
	       (vector-set! v 2 (char=? char #\newline))
	       n)))))
     (x-size
      ,(lambda (port)
	 (let ((v (port/state port)))
	   (let ((port* (vector-ref v 0)))
	     (let ((op (port/operation port* 'X-SIZE)))
	       (and op
		    (let ((n (op port*)))
		      (and n
			   (max (- n (string-length (vector-ref v 1)))
				0)))))))))
     (column
      ,(lambda (port)
	 (let ((v (port/state port)))
	   (let ((port* (vector-ref v 0)))
	     (let ((op (port/operation port* 'COLUMN)))
	       (and op
		    (let ((n (op port*)))
		      (and n
			   (max (- n (string-length (vector-ref v 1)))
				0)))))))))
     (flush-output
      ,(lambda (port)
	 (let ((v (port/state port)))
	   (output-port/flush-output (vector-ref v 0)))))
     (discretionary-flush-output
      ,(lambda (port)
	 (let ((v (port/state port)))
	   (output-port/discretionary-flush (vector-ref v 0))))))
   #f))

(define pp-line-prefix (lambda (prefix) (opt*-lambda (object (port scmutils:default-object) . rest)
  (apply pp
	 object
	 (make-line-prefix-port (if (default-object? port)
				    (current-output-port)
				    port)
				prefix)
	 rest))))

(define pp-comment (pp-line-prefix ";"))



(set! repl:write-result-hash-numbers? #f)

