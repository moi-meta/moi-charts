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

(test "Irregular coordinates, exact hits, ties, limits and isolated samples"
  (expect (map (lambda (x) (nearest-index '#(0 1 11 40) x)) '(-1 0 1 5 6 7 11 40 99))
          => '(0 0 1 1 1 2 2 3 3))
  (expect (nearest-index '#(10) -12) => 0)
  (expect (xy-segments '((1 #f) (3 5) (4 #f) (9 8) (11 1)) 'stepped)
          => '(((3 5)) ((9 8) (11 8) (11 1))))
  (expect (xy-segments '((1 #f) (3 #f)) 'monotone) => '())
  (expect-raises condition? (nearest-index '#() 0))
  (for-each (lambda (bad) (expect-raises condition? (xy-segments bad 'linear)))
    '(((0 1) (0 2)) ((1 1) (-1 1)) ((1 +inf.0)) ((+nan.0 0)) ((1 2 3)) (1)))
  (expect-raises condition? (xy-segments '() 'curve)))

(test "Monotone XY passes through every reading with no extra peaks"
  (let* ([samples '((0 8) (1 22) (47 24) (48 0) (123 0))]
         [points (car (xy-segments samples 'monotone))])
    (for-each (lambda (sample) (expect (member sample points))) samples)
    (for-each (lambda (p)
      (let ([x (car p)] [y (cadr p)])
        (expect (cond [(<= x 1) (<= 8 y 22)] [(<= x 47) (<= 22 y 24)]
                      [(<= x 48) (<= 0 y 24)] [else (zero? y)])))) points)))
