(use-modules (ice-9 rdelim)
             (srfi srfi-1))

;; Read the map into a list of lines, then a vector of strings.
(define lines '())
(for-line-in-file "input.txt"
                  (lambda (line) (set! lines (cons line lines))))
(define rows (list->vector (reverse lines)))

(define n-rows (vector-length rows))
(define n-cols (string-length (vector-ref rows 0)))

;; #t if (r, c) is inside the map and holds a tree.
(define (tree? r c)
  (and (>= r 0) (< r n-rows)
       (>= c 0) (< c n-cols)
       (char=? #\# (string-ref (vector-ref rows r) c))))

;; All trees as (row . col) pairs, in row-major order.
(define trees
  (append-map
   (lambda (r)
     (filter-map (lambda (c) (and (tree? r c) (cons r c)))
                 (iota n-cols)))
   (iota n-rows)))

(define tree-vec (list->vector trees))
(define n (vector-length tree-vec))

;; Count (pair, rotation) hits. Each square is hit twice.
(define (count-hits)
  (let loop-i ((i 0) (total 0))
    (if (= i n)
        total
        (let* ((a  (vector-ref tree-vec i))
               (ar (car a))
               (ac (cdr a)))
          (let loop-j ((j (+ i 1)) (total total))
            (if (= j n)
                (loop-i (+ i 1) total)
                (let* ((b  (vector-ref tree-vec j))
                       (br (car b))
                       (bc (cdr b))
                       (dr (- br ar))
                       (dc (- bc ac)))
                  (loop-j (+ j 1)
                          (if (and (tree? (- ar dc) (+ ac dr))
                                   (tree? (- br dc) (+ bc dr)))
                              (+ total 1)
                              total)))))))))

(format #t "~a~%" (/ (count-hits) 2))
