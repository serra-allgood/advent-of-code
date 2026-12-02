(use-modules (ice-9 match)
	     (ice-9 rdelim)
	     (srfi srfi-1))

(define waypoints '(r o y g b v))

(define (waypoint-index w)
  (list-index (lambda (x) (eq? x w)) waypoints))

(define (waypoint-distance current target)
  (+ 1 (modulo (- (waypoint-index target)
		  (waypoint-index current)
		  1)
	       6)))

(define (track-distance instruc prev)
  (let ((distance (car prev))
	(waypoint (cdr prev))
	(target (string->symbol (string instruc))))
    (cons (+ distance (waypoint-distance waypoint target)) target)))

;; (define (desc a b)
;;   (> ))

;; (define (next-waypoint waypoint)
;;   (car (sort waypoints desc)))

(define (next-waypoint waypoint)
  (match waypoint
    (#\r #\v)
    (#\v #\b)
    (#\b #\g)
    (#\g #\y)
    (#\y #\o)
    (#\o #\r)))

(define* (rearrange-program program #:optional (new-program '()) (current-waypoint #\r))
  (if (not (pair? program))
      (reverse new-program)
      (if (member current-waypoint program)
	  (rearrange-program (delete1! current-waypoint program) (cons current-waypoint new-program) current-waypoint)
	  (rearrange-program program new-program (next-waypoint current-waypoint)))))

(define (part1)
  (call-with-input-file "input.txt"
    (lambda (port)
      (let ((program (string->list (read-line port))))
	(format #t "~a\n" (car (fold track-distance '(0 . r) program)))))))

(define (part2)
  (call-with-input-file "input.txt"
    (lambda (port)
      (let ((program (rearrange-program (string->list (read-line port)))))
	(format #t "~a\n" (car (fold track-distance '(0 . r) program)))))))

(part1)
(part2)
