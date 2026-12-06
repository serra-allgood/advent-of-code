(use-modules (ice-9 rdelim))

(define forest '())

(for-line-in-file "input.txt"
		  (lambda (line)
		    (set! forest (cons (map string (string->list line)) forest))))

(set! forest (reverse forest))

(define square-count 0)

(define* (scan-row index row #:optional (candidates '()))
  (if (not (pair? row))
      candidates
      (let ((head (car row))
	    (tail (cdr row)))
	(if (equal? "#" head)
	    (scan-row (+ 1 index) tail (cons index candidates))
	    (scan-row (+ 1 index) tail candidates)))))

(define (scan-cols first-index second-index forest)
  ;; (format #t "First-index is ~a\n" first-index)
  ;; (format #t "Second-index is ~a\n" second-index)
  ;; (format #t "Forest is ~a\n" forest)
  (when (pair? forest)
    (let loop ((row (car forest))
	       (forest-rest (cdr forest))
	       (distance first-index))
      ;; (format #t "distance is ~a\n" distance)
      (if (and (pair? forest-rest)
	       (not (eq? distance second-index)))
	  (loop (car forest-rest) (cdr forest-rest) (+ distance 1))
	  (when (and (eq? distance second-index)
		     (equal? "#" (list-ref row first-index))
		     (equal? "#" (list-ref row second-index)))
	    (begin
	      ;; (format #t "Incrementing\n")
	      ;; (format #t "first-index is ~a\n" (list-ref row first-index))
	      ;; (format #t "second-index is ~a\n\n" (list-ref row second-index))
	      (set! square-count (+ 1 square-count))))))))

(define (count-squares forest)
  (when (pair? forest)
    (let loop ((col-index 0)
	       (row (car forest)))
      (when (and (pair? row) (equal? "#" (car row)))
	(let ((candidates (scan-row (+ 1 col-index) (cdr row))))
	  ;; (format #t "col-index is ~a and candidates are ~a\n" col-index candidates)
	  (for-each
	   (lambda (candidate)
	     (scan-cols col-index candidate forest))
	   candidates)))
      (when (pair? row)
	(loop (+ 1 col-index) (cdr row))))
    (count-squares (cdr forest))))

;; (format #t "~a\n" forest)
(count-squares forest)
(format #t "~a\n" square-count)
