                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;                      Structures

;; [scmutils-lispkit] stripped MIT declare form

;;; Structures are primitive tensor-like objects.  They are
;;; represented as recursive combinations of down vectors and up
;;; vectors, useful for dealing with derivatives of things with
;;; structured inputs and outputs.


               

               
                                             
              

                 
                
                                    

                      
                         


                               
                                           
  

(define (s:type v)
  (cond ((up? v) up-type-tag)
	((down? v) down-type-tag)
	((abstract-up? v) up-type-tag)
	((abstract-down? v) down-type-tag)
	(else
	 (error "Bad structure -- S:TYPE" v))))

(define (sc:type-predicate v) up-quantity?)
(define (sr:type-predicate v) down-quantity?)


(define (vector->up v)
  ;;(list up-type-tag v)
  v)

(define (vector->down v)
  (list down-type-tag v))

(define (literal-up name size)
  (s:generate size 'up
	      (lambda (i)
		(string->symbol
		 (string-append (symbol->string name)
				"^"
				(number->string i))))))

(define (literal-down name size)
  (s:generate size 'down
	      (lambda (i)
		(string->symbol
		 (string-append (symbol->string name)
				"_"
				(number->string i))))))

(define (s:structure up/down v)
  (case up/down
    ((up contravariant vector up)
     (vector->up v))
    ((down covariant covector down)
     (vector->down v))
    (else
     (error "Bad up/down spec -- S:STRUCTURE"
	    up/down v))))

(define (up->vector v)
  ;;(cadr v)
  v)

(define (down->vector v)
  (cadr v))

(define (s:->vector v)
  (cond ((up? v) (up->vector v))
	((down? v) (down->vector v))
	(else
	 (error "Bad structure -- S:->VECTOR" v))))

(define (up . args)
  (vector->up (list->vector args)))

(define (down . args)
  (vector->down (list->vector args)))


(define (s:opposite v)
  (cond ((up? v) 'down)
	((down? v) 'up)
	(else
	 (error "Bad structure -- S:OPPOSITE" v))))

(define (s:same v)
  (cond ((up? v) 'up)
	((down? v) 'down)
	(else
	 (error "Bad structure -- S:SAME" v))))

(define (s:length v)
  (if (structure? v)
      (vector-length (s:->vector v))
      1))


(define (s:ref v i)
  (if (structure? v)
      (vector-ref (s:->vector v) i)
      (if (fix:= i 0)
	  v
	  (error "Bad structure -- S:REF" v i))))

(define (s:with-substituted-coord v i xi)
  (if (structure? v)
      (s:structure (s:same v)
		   (vector-with-substituted-coord
		    (s:->vector v)
		    i xi))
      (if (fix:= i 0)
	  xi
	  (error "Bad structure -- S:WITH-SUBSTITUTED-COORD" v i xi))))

(define (s:subst struct newval . chain)
  (s:subst-internal struct newval chain))

(define (s:subst-internal struct newval chain)
  (let lp ((chain chain) (struct struct))
    (if (null? chain)
        newval
        (s:generate (s:length struct)
                    (s:same struct)
                    (lambda (i)
                      (if (fix:= i (car chain))
                          (lp (cdr chain) (s:ref struct i))
                          (s:ref struct i)))))))

(define (s:generate n up/down proc)
  (s:structure up/down (v:generate n proc)))

(define (s:forall p s)
  (let ((n (s:length s)))
    (let lp ((i 1) (ans (p (s:ref s 0))))
      (cond ((fix:= i n) ans)
	    ((not ans) ans)
	    (else
	     (lp (fix:+ i 1) (p (s:ref s i))))))))  

(define (s:select . selectors)
  (let lp ((selectors selectors)
	   (ans g:identity)) 
    (if (null? selectors)
	ans
	(lp (cdr selectors)
	    (compose (lambda (s)
		       (s:ref s (car selectors)))
		     ans)))))


(define (s:map-chain proc s)
  (define (walk s rev-chain)
    (if (structure? s)
	(s:generate (s:length s)
		    (s:same s)
		    (lambda (i)
		      (walk (s:ref s i)
			    (cons i rev-chain))))
	(proc s (reverse rev-chain))))
  (walk s '()))

  
                                     
                      

                                               
                                       
  

;;; S:FRINGE recursively traverses a structure, making up a list of
;;; the terminal elements.

(define (s:fringe s)
  (define (walk s ans)
    (if (structure? s)
	(let ((n (s:length s)))
	  (let lp ((i 0) (ans ans))
	    (if (fix:= i n)
		ans
		(lp (fix:+ i 1)
		    (walk (s:ref s i) ans)))))
	(cons s ans)))
  (walk s '()))

(define (s:foreach proc s)
  (define (walk s)
    (if (structure? s)
	(let ((n (s:length s)))
	  (let lp ((i 0))
	    (if (fix:= i n)
		'done
		(begin (walk (s:ref s i))
		       (lp (fix:+ i 1))))))
	(proc s)))
  (walk s))

;;; The following mappers only make sense if, when there is more than
;;; one structure they are all isomorphic.

(define (s:map/r proc . structures)
  (s:map/r/l proc structures))

(define (s:map/r/l proc structures)
  (s:map/l (lambda elements
	     (if (structure? (car elements))
		 (s:map/r/l proc elements)
		 (apply proc elements)))
	   structures))

(define (s:map proc . structures)
  (s:map/l proc structures))

(define (s:map/l proc structures)
  (if (structure? (car structures))
      (s:generate (s:length (car structures))
		  (s:same (car structures))
		  (lambda (i)
		    (apply proc
			   (map (lambda (s) (s:ref s i))
				structures))))
      (apply proc structures)))

(define s:elementwise (lambda (proc) (lambda (. structures)
  (s:map/l proc structures))))

(define structure:elementwise s:elementwise)

;;; Is there a part of thing that the predicate is true of?

(define (rexists pred thing)
  (let tlp ((thing thing))
    (cond ((pred thing) #t)
	  ((vector? thing)
	   (let ((n (vector-length thing)))
	     (let lp ((i 0))
	       (cond ((fix:= i n) #f)
		     ((tlp (vector-ref thing i)))
		     (else (lp (fix:+ i 1)))))))
	  ((structure? thing)
	   (let ((n (s:length thing)))
	     (let lp ((i 0))
	       (cond ((fix:= i n) #f)
		     ((tlp (s:ref thing i)) #t)
		     (else (lp (fix:+ i 1)))))))
	  ((matrix? thing)
	   (tlp (matrix->array thing)))
	  ((pair? thing)
	   (cond ((memq (car thing) type-tags)
		  (let ((v (get-property thing 'expression)))
		    (if (not v)
			#f
			(tlp v))))
		 ((list? thing)
		  (any tlp thing))
		 (else
                  (or (tlp (car thing))
                      (tlp (cdr thing))))))
	  (else #f))))

(define (s:arity v) (v:arity (s:->vector v)))

(define (s:inexact? v) (v:inexact? (s:->vector v)))

(define (s:zero? v) (v:zero? (s:->vector v)))

(define (s:unary v:op v)
  (s:structure (s:same v) (v:op (s:->vector v))))

(define (s:zero-like v) (s:unary v:zero-like v))

(define (s:negate v) (s:unary v:negate v))

(define (s:magnitude v) (complex-norm (s:->vector v)))
(define (s:abs v) (euclidean-norm (s:->vector v)))
(define (s:conjugate v) (s:unary v:conjugate v))

(define (structure=structure v1 v2)
  (and (eq? (s:same v1) (s:same v2))
       (fix:= (s:length v1) (s:length v2))
       (vector=vector (s:->vector v1)
		      (s:->vector v2))))

(define (s:binary v:op v1 v2)
  (let ((up/down (s:same v1)))
    (assert (eq? up/down (s:same v2)))
    (assert (fix:= (s:length v1) (s:length v2)))
    (s:structure up/down
		 (v:op (s:->vector v1)
		       (s:->vector v2)))))

(define (structure+structure v1 v2)
  (s:binary vector+vector v1 v2))

(define (structure-structure v1 v2)
  (s:binary vector-vector v1 v2))


;;; Want to allow matrix multiply too...

(define (s:multiply v1 v2)
  (cond ((s:compatible-for-contraction? v1 v2)
	 (v:dot-product (s:->vector v1) (s:->vector v2)))
	((or *allowing-incompatible-multiplication*
	     (and (or (and (down? v1) (down? v2))
		      (and (up? v1) (up? v2)))
		  (s:forall (lambda (c)
			      (s:compatible-for-contraction? v1 c))
			    v2)))
	 (s:generate (s:length v2) (s:same v2)
		     (lambda (i)
		       (g:* v1 (s:ref v2 i)))))
	(else
	 (bkpt "Incompatible multiplication" v1 v2))))

(define *allowing-incompatible-multiplication* #t)



(define (s:compatible-for-contraction? v1 v2)
  (or (and (down? v1) (up? v2)
	   (s:compatible-elements? v1 v2))
      (and (up? v1) (down? v2)
	   (s:compatible-elements? v1 v2))))

(define (s:compatible-elements? v1 v2)
  (let ((n (s:length v1)))
    (and (fix:= n (s:length v2))
	 (let lp ((i 0))
	   (cond ((fix:= i n) #t)
		 ((or (not (structure? (s:ref v1 i)))
		      (not (structure? (s:ref v2 i))))
		  (lp (fix:+ i 1)))
		 ((s:compatible-for-contraction? (s:ref v1 i)
						 (s:ref v2 i))
		  (lp (fix:+ i 1)))
		 (else #f))))))

  
                                                         

                 
               
                                
                                  
                                                              
                                                               

                 
            
                              
                                
                                                  
                                                   

                 
            
                              
                
                                                

  


;;; Given two structures their outer product makes a structure

(define (s:outer-product struct2 struct1)
  (s:map/r (lambda (s1)
	     (s:map/r (lambda (s2)
			(g:* s1 s2))
		      struct2))
	   struct1))
  
                                 
                           
                              
                              
                               

       

                                            
                                 
                                                    
                                       



                                                 
                                 
                                  
  
                                   
                              
                             
                             
                             
                                   
                             
                             
                             
                                  
                            
                            
                                  
                            
                                   
  
  

(define (structure:expt t n)
  (cond ((fix:= n 1) t)
	((fix:> n 1) (g:* t (structure:expt t (fix:- n 1))))
	(else (error "Cannot: " `(expt ,t ,n)))))


(define (scalar*structure s v)
  (s:structure (s:same v)
	       (scalar*vector s (s:->vector v))))

(define (structure*scalar v s)
  (s:structure (s:same v)
	       (vector*scalar (s:->vector v) s)))


(define (structure/scalar v s)
  (s:structure (s:same v)
	       (vector/scalar (s:->vector v) s)))


;;; Is this redundant with (s:dot-product v v)?

(define (s:square v)
  (let ((vv (s:->vector v)))
    (let ((n (vector-length vv)))
      (if (fix:= n 0)
	  :zero
	  (let lp ((i 1) (sum (g:square (vector-ref vv 0))))
	    (if (fix:= i n)
		sum
		(lp (fix:+ i 1)
		    (g:+ sum (g:square (vector-ref vv i))))))))))

(define (s:dot-product v1 v2)
  (if (not (and (eq? (s:same v1) (s:same v2)) (= (s:dimension v1) (s:dimension v2))))
      (error "Incompatible structures -- S:DOT-PRODUCT" v1 v2))
  (apply g:+ (map g:* (s:fringe v1) (s:fringe v2))))


(define (s:partial-derivative v varspecs)
  (s:structure (s:same v)
	       (v:partial-derivative (s:->vector v) varspecs)))

(define (s:apply v args)
  (s:structure (s:same v)
	       (v:apply (s:->vector v) args)))

(assign-operation 'type                s:type            structure?)
(assign-operation 'type-predicate      sc:type-predicate up?)
(assign-operation 'type-predicate      sr:type-predicate down?)
(assign-operation 'arity               s:arity           structure?)
(assign-operation 'inexact?            s:inexact?        structure?)

(assign-operation 'zero?               s:zero?           structure?)
(assign-operation 'zero-like           s:zero-like       structure?)
(assign-operation 'negate              s:negate          structure?)

(assign-operation 'magnitude           s:magnitude       structure?)
(assign-operation 'abs                 s:abs             structure?)
(assign-operation 'conjugate           s:conjugate       structure?)


(assign-operation '=           structure=structure     structure? structure?)
(assign-operation '+           structure+structure     structure? structure?)
(assign-operation '-           structure-structure     structure? structure?)

(assign-operation '*           s:multiply              structure?    structure?)

(assign-operation 'square      s:square                structure?)

(assign-operation 'dot-product s:dot-product           structure?    structure?)
(assign-operation 'outer-product s:outer-product       structure?    structure?)

(assign-operation '*           scalar*structure        scalar?    structure?)
(assign-operation '*           structure*scalar        structure? scalar?)

(assign-operation '*           scalar*structure        operator?    structure?)
(assign-operation '*           structure*scalar        structure? operator?)

(assign-operation '/           structure/scalar        structure? scalar?)

(assign-operation 'expt        structure:expt          structure? exact-integer?)


                                                   

                                     
                        
                    
  
(assign-operation 'apply       s:apply           structure? any?)

;;; Abstract structures generalize structural quantities.

(define (abstract-up symbol)
  (make-literal up-type-tag symbol))

(define (abstract-down symbol)
  (make-literal abstract-down-type-tag symbol))

(define (as:arity v)
  ;; Default is vector of numbers.
  (get-property v 'arity *at-least-zero*))

(define (ac:zero-like v)
  (let ((z (abstract-up (list 'zero-like v))))
    (add-property! z 'zero #t)
    z))

(define (ar:zero-like v)
  (let ((z (abstract-down (list 'zero-like v))))
    (add-property! z 'zero #t)
    z))

(define-optionals* (make-up-combination operator (reverse? scmutils:default-object))
  (if (default-object? reverse?)
      (lambda operands 
	(make-combination up-type-tag
			  operator operands))
      (lambda operands 
	(make-combination up-type-tag
			  operator (reverse operands)))))

(define-optionals* (make-down-combination operator (reverse? scmutils:default-object))
  (if (default-object? reverse?)
      (lambda operands 
	(make-combination abstract-down-type-tag
			  operator operands))
      (lambda operands 
	(make-combination abstract-down-type-tag
			  operator (reverse operands)))))

(assign-operation 'type           s:type             abstract-structure?)
(assign-operation 'type-predicate sc:type-predicate  abstract-up?)
(assign-operation 'type-predicate sr:type-predicate  abstract-down?)
(assign-operation 'arity          as:arity           abstract-structure?)
(assign-operation 'inexact? (has-property? 'inexact) abstract-structure?)

(assign-operation 'zero?    (has-property? 'zero)    abstract-structure?)
(assign-operation 'zero-like      ac:zero-like       abstract-up?)
(assign-operation 'zero-like      ar:zero-like       abstract-down?)

(assign-operation
   'negate     (make-up-combination 'negate)     abstract-up?)
(assign-operation
   'negate     (make-down-combination 'negate)        abstract-down?)

(assign-operation
   'magnitude  (make-up-combination 'magnitude)  abstract-up?)
(assign-operation
   'magnitude  (make-down-combination 'magnitude)     abstract-down?)

(assign-operation
   'abs        (make-up-combination 'abs)        abstract-up?)
(assign-operation
   'abs        (make-down-combination 'abs)           abstract-down?)

(assign-operation
   'conjugate  (make-up-combination 'conjugate)  abstract-up?)
(assign-operation
   'conjugate  (make-down-combination 'conjugate)     abstract-down?)


;(assign-operation '= structure=structure abstract-structure? abstract-structure?)

(assign-operation
   '+  (make-vector-combination '+) abstract-up? abstract-up?)
(assign-operation
   '+  (make-up-combination '+) up?  abstract-up?)
(assign-operation
   '+  (make-up-combination '+ 'r) abstract-up? up?)

(assign-operation
   '+  (make-down-combination '+)    down?   abstract-down?)
(assign-operation
   '+  (make-down-combination '+ 'r) abstract-down? down?)

(assign-operation
   '-  (make-vector-combination '-) abstract-up? abstract-up?)
(assign-operation
   '-  (make-up-combination '-) up?  abstract-up?)
(assign-operation
   '-  (make-up-combination '-) abstract-up? up?)

(assign-operation
   '-  (make-down-combination '-)    down?   abstract-down?)
(assign-operation
   '-  (make-down-combination '-)    abstract-down? down?)

(assign-operation
   '*  (make-numerical-combination '*)    abstract-structure? abstract-structure?)
(assign-operation
   '*  (make-numerical-combination '*)    structure?          abstract-structure?)
(assign-operation
   '*  (make-numerical-combination '*)    abstract-structure? structure?)

(assign-operation
   '*  (make-up-combination '*)    scalar? abstract-up?)
(assign-operation
   '*  (make-up-combination '* 'r) abstract-up? scalar?)

(assign-operation
   '*  (make-down-combination '*)       scalar?    abstract-down?)
(assign-operation
   '*  (make-down-combination '* 'r)    abstract-down?    scalar?)

(assign-operation
   '*  (make-up-combination '*)    operator? abstract-up?)
(assign-operation
   '*  (make-up-combination '* 'r) abstract-up? operator?)

(assign-operation
   '*  (make-down-combination '*)       operator?    abstract-down?)
(assign-operation
   '*  (make-down-combination '* 'r)    abstract-down?    operator?)

		     
(assign-operation
   '/  (make-up-combination '/)    abstract-up? scalar?)

(assign-operation
   '/  (make-down-combination '/)       abstract-down?    scalar?)

(assign-operation 'partial-derivative
		  (make-up-combination 'partial-derivative)
		  abstract-up? any?)

(assign-operation 'partial-derivative
		  (make-down-combination 'partial-derivative)
		  abstract-down? any?)

;;; An argument list really wants to be represented as an (up) vector
;;; of arguments.  Also, any matrix in the argument list wants to be
;;; converted to a down of ups.

(define (list->up-structure lst)
  (vector->up
   (list->vector (map matrix->structure lst))))

(define (matrix->structure mat)
  (cond ((down? mat) mat)
	((up? mat) mat)
	((matrix? mat)
	 (s:generate (m:num-cols mat) 'down
		     (lambda (j)
		       (s:generate (m:num-rows mat) 'up
				   (lambda (i)
				     (matrix-ref mat i j))))))
	(else mat)))

(define (submatrix s lowdown hidown+1 lowcol hicol+1)
  (cond ((structure? s)
	 (m:submatrix (structure->matrix s) lowdown hidown+1 lowcol hicol+1))
	((matrix? s)
	 (m:submatrix s lowdown hidown+1 lowcol hicol+1))
	(else (error "Wrong type submatrix" s))))

(define (up-structure->list s)
  (vector->list (up->vector s)))

;;; In the following procedures there are extra arguments, ls and rs.
;;; If the input is multiplied by an object of the ls shape on the 
;;; left and the rs shape on the right, the result is a numerical quantity.

;;; Would like one of these...
;;; (* (* O |a>) |b>) = (* (* (s:flip O) |b>) |a>)

;;; (* <a| O |b>) = (* <b| (s:transpose O) |a>)

(define (s:transpose ls ms rs)
   (m->s rs
         (m:transpose (s->m ls ms rs))
         ls))

(define (s:transpose1 ms rs)
  (let ((ls (compatible-shape (g:* ms rs))))
   (m->s rs
         (m:transpose (s->m ls ms rs))
         ls)))

  
                                                               
                                                       
                                                         
                                                                  
                                                        
                                            

             
                          
                                               
                
                                          

         
                            
                                       
                  
                                    

           
                          
                                             
                  
                                      

           
                            
                                         
                
                                        
  

(define (s:inverse ls ms rs)		;but see s:invert...
  (m->s (compatible-shape rs)
	(m:invert
	 (s->m ls ms rs))
	(compatible-shape ls)))

(define (s:inverse1 ms rs)		;but see s:invert...
  (let ((ls (compatible-shape (g:* ms rs))))
    (m->s (compatible-shape rs)
	  (m:invert
	   (s->m ls ms rs))
	  (compatible-shape ls))))

  
                                                            

                 
                                          
                     
                    
                                  
              

             
                                    
                       
                    
                                  
                

               
                                        
                       
                    
                                  
                

               
                                      
                     
                    
                                  
              
  

;;; Sometimes a 2-tensor must be viewed as a matrix for some purpose,
;;; for example to invert it.  The following are the required coercions 
;;; between tensor structures and matrices.  This can not work for 
;;; general structures, such as a 2-down with substructure.

;;; Convention for A^m_n: rightmost index, n, is length of outermost
;;; structure.

;;; a down of n downs each m long -> n downs X m ups

(define (A_mn->Mnm s)			
  (if (and (down? s) (down? (s:ref s 0)))
      (let ((ndowns (s:length s))
	    (ncols (s:length (s:ref s 0))))
	(if (s:forall (lambda (r)
			(and (down? r)
			     (fix:= (s:length r) ncols)))
		      s)
	    (m:generate ndowns ncols
			(lambda (i j)
			  (s:ref (s:ref s i) j)))
	    (error "Not A_mn -- A_mn->Mnm" s)))
      (error "Not A_mn -- A_mn->Mnm" s)))
  
                                                         
                                                  
  

(define (Mnm->A_mn mat)
  (assert (matrix? mat) "Not a matrix -- Mnm->A_mn" mat)
  (s:generate (m:num-rows mat) 'down
	      (lambda (i)
		(s:generate (m:num-cols mat) 'down
			    (lambda (j)
			      (matrix-ref mat i j))))))

  
                                                                             
  
                                       
  
  

;;; a col of n cols each m long -> m downs X n ups

(define (A^mn->Mmn s)
  (if (and (up? s) (up? (s:ref s 0)))
      (let ((ncols (s:length s))
	    (ndowns (s:length (s:ref s 0))))
	(if (s:forall (lambda (r)
			(and (up? r)
			     (fix:= (s:length r) ndowns)))
		      s)
	    (m:generate ndowns ncols
			(lambda (i j)
			  (s:ref (s:ref s j) i)))
	    (error "Not A^mn -- A^mn->Mmn" s)))
      (error "Not A^mn -- A^mn->Mmn" s)))
  
                                                 
                                               
  

(define (Mmn->A^mn mat)
  (assert (matrix? mat) "Not a matrix -- Mmn->A^mn" mat)
  (s:generate (m:num-cols mat) 'up
	      (lambda (j)
		(s:generate (m:num-rows mat) 'up
			    (lambda (i)
			      (matrix-ref mat i j))))))
  
                                                                     
  
                               
  
  

;;; a down of n cols each m long -> m downs X n ups

(define (A^m_n->Mmn s)
  (if (and (down? s) (up? (s:ref s 0)))
      (let ((ndowns (s:length (s:ref s 0))))
	(if (s:forall (lambda (c)
			(and (up? c)
			     (fix:= (s:length c) ndowns)))
		      s)
	    (m:generate ndowns (s:length s)
			(lambda (i j)
			  (s:ref (s:ref s j) i)))
	    (error "Not A^m_n -- A^m_n->Mmn" s)))
      (error "Not A^m_n -- A^m_n->Mmn" s)))
  
                                                    
                                               
  

(define (Mmn->A^m_n mat)
  (assert (matrix? mat) "Not a matrix -- Mmn->A^m_n" mat)
  (s:generate (m:num-cols mat) 'down
	      (lambda (j)
		(s:generate (m:num-rows mat) 'up
			    (lambda (i)
			      (matrix-ref mat i j))))))
  
                                                                         
  
                                 
  
  

;;; a col of n downs each m long -> n downs X m ups

(define (A_m^n->Mnm s)
  (if (and (up? s) (down? (s:ref s 0)))
      (let ((ncols (s:length (s:ref s 0))))
	(if (s:forall (lambda (c)
			(and (down? c)
			     (fix:= (s:length c) ncols)))
		      s)
	    (m:generate (s:length s) ncols
			(lambda (i j)
			  (s:ref (s:ref s i) j)))
	    (error "Not A_m^n -- A_m^n->Mmn" s)))
      (error "Not A_m^n -- A_m^n->Mmn" s)))
  
                                                        
                                                  
  

(define (Mnm->A_m^n mat)
  (assert (matrix? mat) "Not a matrix -- Mnm->A_m^n" mat)
  (s:generate (m:num-rows mat) 'up
	      (lambda (i)
		(s:generate (m:num-cols mat) 'down
			    (lambda (j)
			      (matrix-ref mat i j))))))
  
                                                                             
  
                                     
  
  

;;; A few lonely tensor operations here -- this will expand later.

(define (|2-down?| s)
  (and (down? s) (down? (s:ref s 0))))

(define (|2-up?| s)
  (and (up? s) (up? (s:ref s 0))))

(define (up-of-downs? s)
  (and (up? s) (down? (s:ref s 0))))

(define (down-of-ups? s)
  (and (down? s) (up? (s:ref s 0))))

(define (|2-tensor?| s)
  (or (|2-down?| s) (|2-up?| s) (up-of-downs? s) (down-of-ups? s)))

(define (single-layer-down? s)
  (and (down? s)
       (not (there-exists? (vector->list (s:->vector s)) structure?))))

(define (single-layer-up? s)
  (and (up? s)
       (not (there-exists? (vector->list (s:->vector s)) structure?))))


(define (structure->matrix s)
  (cond ((|2-down?| s) (A_mn->Mnm s))
	((|2-up?| s) (A^mn->Mmn s))
	((up-of-downs? s) (A_m^n->Mnm s))
	((down-of-ups? s) (A^m_n->Mmn s))
	(else (error "structure->matrix" s))))

(define (s:invert s)
  (cond ((|2-down?| s)
	 (Mmn->A^mn (m:invert (m:transpose (A_mn->Mnm s)))))
	((|2-up?| s)
	 (Mnm->A_mn (m:invert (m:transpose (A^mn->Mmn s)))))
	((up-of-downs? s)
	 (Mnm->A_m^n (m:invert (A_m^n->Mnm s))))
	((down-of-ups? s)
	 (Mmn->A^m_n (m:invert (A^m_n->Mmn s))))
	(else (error "s:invert" s))))

  
                                                            

                 
                                          
                     
                    
                              
              

             
                                    
                       
                    
                              
                

               
                                        
                       
                    
                              
                

               
                                      
                     
                    
                              
              
  

(define (scalar/tensor x s)
  (g:* x (s:invert s)))

(define (s:solve-linear-left M product)
  (let ((cp (compatible-shape product)))
    (let ((cr (compatible-shape (g:* cp M))))
      (g:* (s:inverse cp M cr) product))))

(define (s:solve-linear-right product M)
  (let ((cp (compatible-shape product)))
    (let ((cr (compatible-shape (g:* M cp))))
      (g:* product (s:inverse cr M cp)))))

(define (s:divide-by-structure rv s)
  (s:solve-linear-left s rv))

  
              

                                        
                       
                    
                                       
                

                                      
                     
                    
                                       
              


                                        

                                          
                       
                    
                                       
  
          
  

                                    
                     
                                    
  
        
  
  

  
                        
                    
                                          
           
                                          
                  
                              
                  
                              
                                  

                                
                                

                                
                                


                                                               
                                                       
                                                         
                                                                  
                                                        
                           

             
                          
                                               
                
                                          

         
                            
                                       
                  
                              

           
                          
                                             
                  
  
                                
  

           
                            
                                         
                
  
                                  
  

                                                                           
                                                                     
                                                                       
  



(assign-operation 'invert             s:invert                   |2-tensor?|)

(assign-operation '/                   scalar/tensor                   scalar?     |2-tensor?|)
(assign-operation '/                   s:divide-by-structure           structure?  structure?)

(assign-operation 'solve-linear-right  scalar/tensor                   scalar?     |2-tensor?|)
(assign-operation 'solve-linear-right  s:solve-linear-right            structure?  structure?)

(assign-operation 'solve-linear-left   (lambda (x y) (scalar/tensor y x))   |2-tensor?|     scalar?)
(assign-operation 'solve-linear-left   s:solve-linear-left             structure?  structure?)

(assign-operation 'solve-linear        (lambda (x y) (scalar/tensor y x))   |2-tensor?|     scalar?)
(assign-operation 'solve-linear        s:solve-linear-left             structure?  structure?)


(define (s:determinant s)
  (m:determinant (structure->matrix s)))

(define (s:trace s)
  (m:trace (structure->matrix s)))

(assign-operation 'determinant s:determinant |2-tensor?|)
(assign-operation 'trace       s:trace       |2-tensor?|)

;;; This just changes the up and downness of a structure

(define (flip-indices s)
  (if (structure? s)
      (s:generate (s:length s)
		  (s:opposite s)
		  (lambda (i)
		    (flip-indices (s:ref s i))))
      s))
  
                                                         
  
                                       
  
  


(define (flip-outer-index s)
  (assert (structure? s))
  (s:generate (s:length s) (s:opposite s)
	      (lambda (i) (s:ref s i))))
  
                                                             
  
                                     
  
  

(define (typical-object s)
  (if (structure? s)
      (s:generate (s:length s) (s:same s)
		  (lambda (i)
		    (typical-object (s:ref s i))))
      (generate-uninterned-symbol 'x)))
  
                                                             
  
                                                        
  
  

(define (structure->access-chains struct)
  (let lp ((struct struct) (chain '()))
    (if (structure? struct)
	(s:generate (s:length struct) (s:same struct)
		    (lambda (i)
		      (lp (s:ref struct i) (cons i chain))))
	(reverse chain))))
  
                                                                       
  
                                                             
  
  


(define (structure->prototype name struct)
  (s:map/r (lambda (chain)
	     (string->symbol
	      (string-append (symbol->string name)
	        (apply string-append
		       (map (lambda (el)
			      (string-append ":"
					     (number->string el)))
			    chain)))))
	   (structure->access-chains struct)))
  
                                                                        
  
                                                                           
  
  


  
                                  

                                                
                            

                           
                                                 
  



;;; A thing that can multiply s and produces the number zero.

(define (compatible-zero s)
  (if (structure? s)
      (flip-indices (s:zero-like s))
      (g:zero-like s)))

(define dual-zero compatible-zero)
  
                                                              
  
                                       
  
  


;;; A thing that can multiply s and produce a numerical quantity.

(define (compatible-shape s)
  (if (structure? s)
      (typical-object (flip-indices s))
      (typical-object s)))
  
                                                               
  
                                                            
  
  

(define (s:transpose-outer struct)
  (s:generate (s:length (s:ref struct 0))
	      (s:same (s:ref struct 0))
	      (lambda (i)
		(s:generate (s:length struct)
			    (s:same struct)
			    (lambda (j)
			      (s:ref (s:ref struct j)
				     i))))))
  
                                           
                                         

           
                        
                  
                 
                    

                       
  
                    
              
                    
               
  
  

;;; contract assumes multi-index cubical structures

(define (s:contract struct index1 index2)
  (let ((scripts
	 (let lp ((s struct))
	   (if (structure? s)
	       (cons (cons (s:same s) (s:length s))
		     (lp (s:ref s 0)))
	       '()))))
    (assert (every (lambda (x)
		     (or (eq? (car x) 'up) (eq? (car x) 'down)))
		   scripts))
    (assert (not (eq? (car (list-ref scripts index1))
		      (car (list-ref scripts index2)))))

    (let lp ((scripts scripts) (indices '()) (index-number 0))
      (if (not (null? scripts))
	  (cond ((or (fix:= index-number index1)
		     (fix:= index-number index2))
		 (lp (cdr scripts)
		     (append indices (list 'index))
		     (fix:+ index-number 1)))
		(else
		 (s:generate (cdar scripts) (caar scripts)
			     (lambda (i)
			       (lp (cdr scripts)
				   (append indices (list i))
				   (fix:+ index-number 1))))))
	  (g:sigma (lambda (i)
		     (ref-internal struct
				   (list-with-substituted-coord 
				     (list-with-substituted-coord
				      indices index1 i)
				     index2 i)))
		   0
		   (fix:- (s:length struct) 1))))))

;;; beginning of ultra-flatten

(define (ultra-flatten s)
  (if (structure? s)
      (apply append
	     (map ultra-flatten
		  (vector->list (s:->vector s))))
      (list s)))

  
                                                           
                            

                                 
  

(define (s:dimension s)
  (if (structure? s)
      (reduce fix:+
	      0
	      (map s:dimension
		   (vector->list (s:->vector s))))
      1))

  
                                                         
         
  

(assign-operation 'dimension s:dimension  structure?)



(define (ultra-unflatten shape list)
  (if (structure? shape)
      (let lp ((s '()) (i 0) (list list))
	(if (fix:< i (s:length shape))
	    (lp (cons (ultra-unflatten (s:ref shape i) list) s)
		(fix:+ i 1)
		(list-tail list (s:dimension (s:ref shape i))))
	    (s:structure (s:same shape) (list->vector (reverse s)))
	    ))
      (car list)))
  
                
                                                     
                                 
                                                        

                       
                                                
                            
                                                    
                                       
  


  
          
                 
                             
                               

               
                       
                 
                              
                                 

                         
                                                                        
                                                                         
  

(define *careful-conversion* #t)

(define (s->m ls ms rs)
  (if *careful-conversion*
      (assert (numerical-quantity? (g:* ls (g:* ms rs)))
              "Innapropriate s->m" ls ms rs))
  (let ((ndowns (s:dimension ls))
	(ncols (s:dimension rs)))
    (m:generate ndowns ncols
		(lambda (i j)
		  (g:* (ultra-unflatten
			ls
			(vector->list
			 (v:make-basis-unit ndowns i)))
		       (g:* ms
			    (ultra-unflatten
			     rs
			     (vector->list
			      (v:make-basis-unit ncols j)))))))))

  
                                      
                               
                               
                               
                                
  


(define (m->s ls m rs)
  (let ((ncols (m:num-cols m))
	(col-shape (compatible-shape ls)))
    (let ((ms
           (ultra-unflatten (compatible-shape rs)
                            (let lp ((j 0))
                              (if (fix:= j ncols)
                                  '()
                                  (let ((colj (m:nth-col m j)))
                                    (cons (ultra-unflatten col-shape
                                                           (vector->list colj))
                                          (lp (fix:+ j 1)))))))))
      (if *careful-conversion*
          (assert (numerical-quantity? (g:* ls (g:* ms rs)))
                  "Innapropriate m->s" ls ms rs))
      ms)))

  
                                                   
                                                                        
                                                                         
  

;;; Any one argument function of a structure can be seen
;;; as a matrix.  This is only useful if the function 
;;; has a linear multiplier (e.g. derivative)

(define as-matrix (lambda (F) (lambda (s)
  (let ((v (F s)))
    (s->m (compatible-shape (g:* v s)) v s)))))

  
                           
                                              


                 
                      
                
                   
                      
         
                   
                         


                                            

                             
  
               
                                                       
                                                         
                                                         
                                                         
                                                          
                                                         
                                                           
                                                           
                                                           
                                                            
                                                         
                                                           
                                                           
                                                           
                                                            
                                                         
                                                           
                                                           
                                                           
                                                            
                                                         
                                                           
                                                           
                                                           
                                                             
  

                           
                              
   
  
                                
                  
                  
                  
                   
  
  