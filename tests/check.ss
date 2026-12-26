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

(test "Moving windows stay bounded and preserve the anchor"
  (expect (zoom '(0 600) '(0 600) 2 1/3) => '(100 400))
  (expect (pinch '(0 600) '(100 400) 2 1/2 1/3) => '(200 350))
  (expect (pan '(0 600) '(100 400) 800) => '(300 600))
  (expect (pan '(0 600) '(100 400) -800) => '(0 300))
  (expect (zoom '(0 600) '(100 400) .2 0) => '(0 600))
  (expect-raises error? (zoom '(0 60) '(0 40) 0 0))
  (expect-raises error? (pinch '(0 60) '(0 100) 2 0 1))
  (expect-raises error? (pan '(0 60) '(5 10) +nan.0)))

(test "Streaming evicts the oldest samples and leaves snapshots untouched"
  (define history (append-sample (stream 3) 0 1))
  (define recent (fold-left (lambda (h x) (append-sample h x (and (odd? x) x))) history (cdr (iota 100))))
  (define snapshot (stream-samples recent))
  (expect snapshot => '((97 97) (98 #f) (99 99)))
  (set-car! (car snapshot) 0)
  (expect (caar (stream-samples recent)) => 97)
  (expect (stream-samples history) => '((0 1)))
  (expect-raises error? (append-sample recent 99 0))
  (expect-raises error? (append-sample recent 120 +inf.0))
  (expect-raises error? (stream 0)))

(test "Screen buckets retain extrema and gaps even when the timestamps cluster"
  (define raw (map (lambda (x) (list x (case x [(135) 999] [(136) -888] [(140 141) #f] [else 5]))) (iota 10001)))
  (define indexed (prepare-trace raw))
  (define small (trace-window indexed 0 10000 20))
  (expect (< (length small) 89))
  (expect (and (member '(135 999) small) (member '(136 -888) small) (member '(140 #f) small) #t))
  (expect (caar small) => 0)
  (expect (car (last-pair small)) => '(10000 5))
  (expect (trace-window indexed 134.5 136.5 50) => '((134 5) (135 999) (136 -888) (137 5)))
  (expect (length (xy-segments small 'linear)) => 2)
  (expect-raises error? (trace-window indexed 0 1 0))
  (expect-raises error? (prepare-trace '((2 1) (2 #f)))))

(test "Long sequences of fractional pinches keep timestamps bounded"
  (define full '(1700000000000 1700000036000))
  (let loop ([i 0] [window full])
    (expect (<= (car full) (car window)))
    (expect (< (car window) (cadr window)))
    (expect (<= (cadr window) (cadr full)))
    (when (< i 2000)
      (loop (+ 1 i) (pinch full window (if (odd? i) 1.02 .981) .38 .39)))))

(test "A gap crossing a narrow window cannot become a continuous line"
  (define scan (prepare-trace '((0 8) (4 #f) (10 9) (20 3))))
  (expect (trace-window scan 5 7 1) => '((4 #f) (10 9)))
  (expect (trace-window scan 11 19 1) => '((10 9) (20 3)))
  (expect (trace-window scan 20 21 1) => '((20 3)))
  (expect-raises error? (trace-window scan 2 2 1)))

(test "Nice steps cover signed ranges, singletons, decimal fractions and huge offsets"
  (expect (linear-ticks -3 17 4) => '(-5 0 5 10 15 20))
  (expect (linear-ticks 0 1 4) => '(0 1/4 1/2 3/4 1))
  (expect (linear-ticks 9/10 11/10 2) => '(9/10 1 11/10))
  (define n (expt 10 32))
  (expect (linear-ticks n (+ n 2) 2) => (list n (+ n 1) (+ n 2)))
  (expect (apply < (linear-ticks 0 0 4)))
  (expect-raises error? (linear-ticks +inf.0 +inf.0 4))
  (expect-raises error? (linear-ticks 1 0 3))
  (expect-raises error? (linear-ticks 1 3 65)))

(test "Decade anchors are positive and sparse across a wide dynamic range"
  (expect (log-ticks 1 10 4) => '(1 2 5 10))
  (expect (log-ticks 1/80 70 4) => '(1/100 1/10 1 10 100))
  (expect (log-ticks 1 10000000 3) => '(1 1000 1000000 10000000))
  (expect (<= (length (log-ticks 1e-300 1e300 5)) 6))
  (expect-raises error? (log-ticks 0 100 4))
  (expect-raises error? (log-ticks -10 -1 4)))

(test "UTC dates are portable before 1970, across leap days and at second boundaries"
  (expect (calendar-label -1) => "1969-12-31 23:59:59")
  (expect (calendar-label -2203891200) => "1900-03-01")
  (expect (calendar-label 951782400) => "2000-02-29")
  (expect (calendar-label 1709164800) => "2024-02-29")
  (expect (calendar-label 253402300799) => "9999-12-31 23:59:59")
  (expect-raises error? (calendar-label 1.5))
  (expect-raises error? (calendar-ticks 0 1 'invalid 3)))

(test "UTC ticks use real months and Monday weeks, with bounded output"
  (expect (calendar-ticks 1706745600 1711929600 'month 4)
    => '(1706745600 1709251200 1711929600))
  (expect (calendar-ticks 0 1 'week 5) => '(-259200 345600))
  (expect (calendar-ticks 0 13 'auto 4) => '(0 5 10 15))
  (for-each
    (lambda (unit)
      (let ([xs (calendar-ticks -62135596800 253402300799 unit 6)])
        (expect (<= (length xs) 8))
        (expect (apply < xs))
        (expect (car xs) => -62135596800)
        (expect (car (last-pair xs)) => 253402300799)))
    '(auto year month week day hour minute second)))

(test "Blocked reduction matches a scalar trace after wraps, gaps and changing windows"
  (for-each
    (lambda (n)
      (let ([ring (live-trace n)] [latest '()])
        (expect (trace-at ring 0) => #f)
        (expect (trace-window ring 0 1 4) => '())
        (do ([i 0 (+ i 1)]) ((= i (+ (* n 3) 50)))
          (let* ([x (* 3 i)] [y (and (not (zero? (mod i 179))) (- (mod (* 11 i) 81) 36))])
            (push-sample! ring x y)
            (set! latest (cons (list x y) latest))
            (when (zero? (mod i 29))
              (let* ([ordered (reverse (list-head latest (min (+ i 1) n)))]
                     [reference (prepare-trace ordered)] [lo (- x (* n 2))])
                (expect (trace-at ring (- x 1)) => (list x y))
                (expect (trace-window ring lo (+ x 30) 3)
                  => (trace-window reference lo (+ x 30) 3))
                (expect (trace-window ring (- x 9) x 9)
                  => (trace-window reference (- x 9) x 9))))))
        (expect-raises error? (push-sample! ring 1 2))))
    '(1 63 64 65 127 129 500)))

(test "Million-sample zoom preserves isolated extrema and exact gaps"
  (define trace
    (prepare-trace
      (map (lambda (i) (list i (case i [(55555) 800] [(55556) -900] [(65001) #f] [else 1])))
           (iota 1000000))))
  (define reduced (trace-window trace 0 999999 320))
  (expect (member '(55555 800) reduced))
  (expect (member '(55556 -900) reduced))
  (expect (member '(65001 #f) reduced))
  (expect (<= (length reduced) (+ 8 (* 4 320))))
  (expect (trace-at trace 55555.5) => '(55555 800))
  (expect-raises error? (push-sample! trace 1000001 3))
  (expect-raises error? (live-trace 0)))
