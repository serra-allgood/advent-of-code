(use-modules (goblins)
	     (goblins actor-lib cell)
	     (goblins actor-lib common)
	     (goblins actor-lib methods)
	     (goblins actor-lib pubsub)
	     (goblins utils hashmap)
	     (ice-9 match)
	     (ice-9 rdelim)
	     (ice-9 threads)
	     (srfi srfi-1))

(define (read-input)
  (call-with-input-file "2026/day5/input.txt"
    (lambda (port)
      (string-split (read-line port) char-whitespace?))))

(define (make-string-mapper src target)
  (lambda (chr)
    (if (char=? src chr)
	target
	chr)))

(define 1->9 (make-string-mapper #\1 #\9))
(define 0->4 (make-string-mapper #\0 #\4))

(define (apply-btn btn acc)
  (let ((result (match btn
		  ("[6]"
		   (if (equal? acc "0")
		       "6"
		       (string-append acc "6")))
		  ("[bksp]"
		   (let ((result (reverse (cdr (reverse (string->list acc))))))
		     (if (eq? result '())
			 "0"
			 (list->string result))))
		  ("[*8]"
		   (number->string (* 8 (string->number acc))))
		  ("[*]"
		   (number->string (* 9 (string->number acc))))
		  ("[9]"
		   (if (equal? acc "0")
		       "9"
		       (string-append acc "9")))
		  ("[1->9]"
		   (string-map 1->9 acc))
		  ("[0->4]"
		   (string-map 0->4 acc))
		  ("[/3]"
		   (number->string (floor-quotient (string->number acc) 3)))
		  ("[/2]"
		   (number->string (floor-quotient (string->number acc) 2)))
		  ("[*9]"
		   (number->string (* 9 (string->number acc))))
		  ("[oct]"
		   (format #f "~o" (string->number acc)))
		  ("0"
		   "0"))))
    (if (> (string-length result) 4)
	acc
	result)))

(define (run-permutation lst)
  (string->number (fold apply-btn "0" lst)))

(define* (^number-list become pubsub)
  (define unexplored (spawn ^cell '(0)))
  (define seen (spawn ^seteq 0))
  (methods
   ((seen? num) ($ seen 'member? num))
   ((sum) (fold + 0 ($ seen 'as-list)))
   ((add result)
    ($ seen 'add result)
    ($ unexplored (cons result ($ unexplored))))
   ((explore)
    (match ($ unexplored)
      (()
       #f)
      ((head tail ...)
       ($ unexplored tail)
       head)))))

(define (make-chain-spawner btn-list number-list pubsub)
  (define stop-check (spawn ^cell #f))
  (define permutation (spawn ^cell '()))
  (define (^dead-end become)
    (methods
     ((dead-end?) #t)
     ((link) (error "dead-end chain"))))
  (define* (^chain become btns prev)
    (define btn (car btns))
    (methods
     ((dead-end?) #f)
     ((link)
      (let* ((exploration ($ number-list 'explore))
	     (results (if exploration
			  (map (lambda (btn) (string->number (apply-btn btn (number->string exploration))))
			       btn-list)
			  '()))
	     (results (filter
		       (lambda (ele) (not (nil? ele)))
		       (map (lambda (result)
			      (if ($ number-list 'seen? result)
				  '()
				  result))
			    results))))
	(for-each (lambda (result) ($ number-list 'add result)) results)
	results
	;; (if (zero? (length progress-candidates))
	;;   (become (^dead-end become) '())
	;;   (begin
	;;     ($ permutation (car progress-candidates))
	;;     (become (^chain become btn-list) (cdr progress-candidates))))
	))))
  (lambda (lst prev)
    ($ permutation lst)
    (spawn ^chain btn-list prev)))

(define (build-permutation-lists btns)
  (define acc '(("0")))
  (let loop ((i 0))
    (if (>= i (length btns))
	acc
	(begin
	  (let inner-loop ((j 0))
	    (when (< j (length btns))
	      (let innermost ((k 0))
		(when (and (< k (length btns)))
		  (set! acc (cons (list (list-ref btns i) (list-ref btns j) (list-ref btns k)) acc))
		  (innermost (+ k 1))))
	      (set! acc (cons (list (list-ref btns i) (list-ref btns j)) acc))
	      (inner-loop (+ j 1))))
	  (set! acc (cons (list (list-ref btns i)) acc))
	  (loop (+ i 1))))))

(define a-vat (spawn-vat))

(define (calculate-sum btns)
  (with-vat
   a-vat
   (define pubsub (spawn ^pubsub))
   (define number-list (spawn ^number-list pubsub))
   (define spawn-chain (make-chain-spawner btns number-list pubsub))
   (define (explore-chain permutation-chain)
     (let ((results ($ permutation-chain 'link)))
       (for-each (lambda (result) (explore-chain (spawn-chain '() result))) results)))
   (for-each
    (lambda (btn)
		(let ((permutation-chain (spawn-chain '() 0)))
		  (explore-chain permutation-chain)))
    btns)
   ($ number-list 'sum)))

(format #t "~a\n" (calculate-sum (read-input)))

(define (calc-distinct-nums permutations)
  (fold (lambda (permutation prev)
	  (let ((result (run-permutation permutation)))
	    (if (member result prev)
		prev
		(cons result prev))))
	'() permutations))

(format #t "~a\n"
	(fold + 0
	      (calc-distinct-nums
	       (build-permutation-lists (read-input)))))
