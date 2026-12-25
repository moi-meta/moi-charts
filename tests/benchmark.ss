;; Host CPU and Scheme allocation only. For renderer cost, run moi's vectors suite.
(import (chezscheme) (moi-charts scale))
(define (report n iterations)
  (define samples (map (lambda (i) (sin (* .13 i))) (iota n)))
  (define (sample i) (trace-points samples (mod i n)))
  (define (run)
    (let ([start (current-time 'time-monotonic)] [bytes (sstats-bytes (statistics))] [peak 0])
      (do ([i 0 (+ i 1)]) ((= i iterations))
        (let ([size (length (sample i))])
          (when (> size 181) (error 'trace "unbounded point count" size))
          (set! peak (max peak size))))
      (let ([dt (time-difference (current-time 'time-monotonic) start)])
        (printf "~a samples, ~a traces, <=~a points, ~a us/trace, ~a Scheme bytes/trace\n"
          n iterations peak
          (quotient (+ (* 1000000000 (time-second dt)) (time-nanosecond dt)) (* 1000 iterations))
          (quotient (- (sstats-bytes (statistics)) bytes) iterations)))))
  (sample 0)
  (collect)
  (run))
(report 7 200)
(report 10001 100)
(report 100001 20)

;; Isolate raw input lookup from interpolation, rendering and model updates.
(define (lookup-benchmark n)
  (define count 100000)
  (define xs (list->vector (map (lambda (i) (+ (* 5 i) (mod i 3))) (iota n))))
  (define (lookup i) (nearest-index xs (mod (* i 233) (* 5 n))))
  (lookup 0)
  (collect)
  (let ([start (current-time 'time-monotonic)] [bytes (sstats-bytes (statistics))])
    (let loop ([i 0] [sum 0])
      (if (< i count) (loop (+ i 1) (+ sum (lookup i)))
          (let ([dt (time-difference (current-time 'time-monotonic) start)])
            (unless (positive? sum) (error 'lookup "missing results"))
            (printf "~a timestamps, ~a queries, ~a ns/query, ~a bytes/query\n"
              n count
              (quotient (+ (* 1000000000 (time-second dt)) (time-nanosecond dt)) count)
              (quotient (- (sstats-bytes (statistics)) bytes) count)))))))
(for-each lookup-benchmark '(37 433 100001))

;; Warm the index before timing. Vary the left edge on each request.
(define (benchmark name count sample)
  (sample 0)
  (collect)
  (let ([start (current-time 'time-monotonic)] [bytes (sstats-bytes (statistics))])
    (do ([i 0 (+ i 1)]) ((= i count)) (sample i))
    (let ([dt (time-difference (current-time 'time-monotonic) start)])
      (printf "~a over ~a iterations, ~a ns/op, ~a bytes/op\n" name count
        (div (+ (* 1000000000 (time-second dt)) (time-nanosecond dt)) count)
        (div (- (sstats-bytes (statistics)) bytes) count)))))
(let ([trace (prepare-trace (map (lambda (x) (list x (if (= x 20000) 999 (mod x 83))))
                            (iota 100001)))])
  (benchmark "100001 readings to 320 buckets" 50
    (lambda (i)
      (let ([ps (trace-window trace i 100000 320)])
        (unless (and (<= (length ps) 1282) (member '(20000 999) ps))
          (error 'reduce "lost peak or exceeded point budget")))))
  (benchmark "500-reading pan in 100001" 1000
    (lambda (i) (trace-window trace i (+ i 499) 120))))
(let ([history (stream 256)] [x 0])
  (benchmark "rolling append" 100000
    (lambda (i)
      (set! x (+ 1 x))
      (set! history (append-sample history x i))))
  (unless (= (length (stream-samples history)) 256) (error 'stream "capacity")))

(benchmark "linear bounds and ticks" 20000 (lambda (i) (linear-ticks (- i 14) (+ i 670) 6)))
(benchmark "logarithmic ticks" 20000 (lambda (i) (log-ticks 1 (+ i 5) 6)))
(benchmark "UTC months including leap day" 20000
  (lambda (i) (calendar-ticks 1704067200 (+ 1714521600 i) 'month 6)))
(benchmark "UTC labels" 20000 (lambda (i) (calendar-label (+ 1704067200 i))))
