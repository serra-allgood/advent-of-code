(use-modules (ice-9 textual-ports)
	     (ice-9 rdelim)
	     (srfi srfi-1))

(define (consistent? n code)
  (let ((slots (make-vector n #f)))
    (let loop ((i 0))
      (if (= i (string-length code))
          #t
          (let ((c (string-ref code i))
                (k (modulo i n)))
            (cond ((char=? c #\?) (loop (+ i 1)))
                  ((not (vector-ref slots k))
                   (vector-set! slots k c)
                   (loop (+ i 1)))
                  ((char=? (vector-ref slots k) c) (loop (+ i 1)))
                  (else #f)))))))

(define (min-instructions code)
  (let loop ((n 1))
    (if (consistent? n code)
        n
        (loop (+ n 1)))))

(define (read-lines file)
  (call-with-input-file file
    (lambda (port)
      (let loop ((line (read-line port)) (acc '()))
        (if (eof-object? line)
            (reverse acc)
            (loop (read-line port) (cons line acc)))))))

(define (read-file file)
  (call-with-input-file file
    (lambda (port)
      (let ((file-str (get-string-all port)))
	(list->string (remove char-whitespace? (string->list file-str)))))))

(format #t "~a\n"
        (fold + 0
              (map min-instructions
                   (remove string-null? (read-lines "input.txt")))))

(format #t "~a\n"
	(min-instructions (read-file "input.txt")))
