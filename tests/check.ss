(import (chezscheme) (moi test) (moi-charts scale))

(test-each "Series normalization" [points scale expected]
  [['() 1 '()]
   ['(0 0) 1 '(0 0)]
   ['(2 4) 1/2 '(1/4 1/2)]
   ['(1 2) 3 '(1/2 1)]]
  (expect (series points scale) => expected))

(test "Reject negative samples"
  (expect-raises error? (series '(-1) 0)))

(test "Flat, empty, singleton and finite extremes"
  (expect (trace-points '() #f) => '())
  (expect (trace-points '(9) 0) => '((1/2 1/2)))
  (expect (for-all (lambda (p) (= 1/2 (cadr p))) (trace-points '(2 2 2) 1)))
  (expect (member '(1/2 1/2) (trace-points '(-1e308 0 1e308) 1)))
  (expect-raises error? (trace-points '(1 +nan.0) #f))
  (expect-raises error? (trace-points '(1 3) 2))
  (expect-raises error? (series '(4) +inf.0)))

(test "Cubic segments interpolate signed samples without overshoot"
  (let* ([xs '(-8 4 2 2 3 12 -5)] [v (list->vector xs)] [points (trace-points xs 3)])
    (do ([i 0 (+ i 1)]) ((= i 7))
      (expect (member (list (/ i 6) (/ (+ 8 (vector-ref v i)) 20)) points)))
    (for-each
      (lambda (p)
        (let* ([i (min 5 (floor (* 6 (car p))))] [a (vector-ref v i)] [b (vector-ref v (+ i 1))])
          (expect (<= (min a b) (- (* 20 (cadr p)) 8) (max a b)))))
      points)))

(test "Dense data preserves spikes, troughs, endpoints and the cursor"
  (let* ([xs (map (lambda (i) (case i [(76) 100] [(80) -100] [else 0])) (iota 10001))]
         [points (trace-points xs 79)])
    (expect (<= (length points) 163))
    (expect (member '(19/2500 1) points))
    (expect (member '(1/125 0) points))
    (expect (member '(79/10000 1/2) points))
    (expect (equal? (car points) '(0 1/2)))
    (expect (equal? (car (reverse points)) '(1 1/2)))
    (expect (for-all (lambda (a b) (< (car a) (car b))) (reverse (cdr (reverse points))) (cdr points)))))
