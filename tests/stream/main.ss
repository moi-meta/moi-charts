;; Measure actual paint callbacks for distinct incoming samples. Start the
;; clock after warmup and exclude launch and package loading from allocation.
(import (chezscheme) (prefix (moi) m:) (prefix (moi view) v:)
        (prefix (moi-charts) charts:) (prefix (moi-charts scale) scale:))
(define palette (charts:palette #x10121c #xffffff #xc4cada #x83f6a4 number->string))
(define (append-tick ring i)
  (scale:append-sample ring i (exact (round (+ 120 (* 30 (sin (* .04 i))))))))
(define initial (fold-left append-tick (scale:stream 256) (iota 256)))
;; Opt into the composition workload without changing the historical stream.
(define styled? (equal? (getenv "MOI_CHART_CASE") "styled"))
(define mixed? (or styled? (equal? (getenv "MOI_CHART_CASE") "mixed")))
(define previous #f)
(define previous-x #f)
(define intervals '())
(define start-bytes 0)
(define builds 0)
(define construction 0)
(define (now)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1000000000 (time-second t)) (time-nanosecond t))))
(define (record! x)
  (unless (or (equal? previous-x x) (< x 280))
    (let ([time (now)])
      (if previous
          (set! intervals (cons (- time previous) intervals))
          (set! start-bytes (sstats-bytes (statistics))))
      (set! previous time)
      (set! previous-x x))))
(define (finish)
  (let* ([bytes (- (sstats-bytes (statistics)) start-bytes)]
         [ordered (list-sort < intervals)] [n (length ordered)])
    (when (zero? n) (error 'benchmark "No distinct paint intervals"))
    (m:log-line (format "STREAM ~a paints p50 ~a us p95 ~a us >25ms ~a bytes/paint ~a"
      n (quotient (list-ref ordered (div n 2)) 1000)
      (quotient (list-ref ordered (div (* 95 n) 100)) 1000)
      (length (filter (lambda (ns) (> ns 25000000)) ordered))
      (div bytes n)))
    (when mixed?
      (m:log-line (format "~a ~a preparations, mean ~a us/build"
                          (if styled? "STYLED" "MIXED") builds (div construction (* 1000 builds)))))
    (m:request-quit!)))
(define (update state event)
  (case (car event)
    [(start) (m:with-effects state (m:every 'ingest (/ 1.0 60)))]
    [(timer)
     (let ([x (+ 1 (car state))])
       (if (or (>= (length intervals) 180) (> x 780))
           (begin (finish) state)
           (cons x (append-tick (cdr state) x))))]
    [else state]))
(define (mixed x)
  (define (wave i) (+ 48 (* 30 (sin (* .18 (+ i x))))))
  (define (change i) (- (mod (+ i x) 19) 8))
  (define start (now))
  (define result
    (apply charts:chart 'mixed
      (charts:title "Signed bars and line")
      (if styled?
          (charts:bar-series "Delta" (map change (iota 32)) (charts:gradient #x75eddf #x3978ab))
          (charts:bar-series "Delta" (map change (iota 32))))
      (if styled?
          (charts:line-series "Level" (map wave (iota 32)) (charts:axis-side 'right)
            (charts:curve 'monotone) (charts:point-shape 'diamond 3) (charts:line-style 2 7 4))
          (charts:line-series "Level" (map wave (iota 32)) (charts:axis-side 'right)
            (charts:curve 'monotone)))
      (charts:tooltip 'shared)
      (charts:selection "Level" (mod x 32) (lambda (name i) #f))
      (charts:legend 'bottom)
      (if styled? (list (charts:y-axis 'right (charts:log-scale))) '())))
  (when (>= x 280)
    (set! construction (+ construction (- (now) start)))
    (set! builds (+ 1 builds)))
  result)
(define (timeline state)
  (let* ([x (car state)]
         [trace (charts:dataset "Pulse" #xff7880 (scale:stream-samples (cdr state)) 'linear)]
         [chart (charts:plot (list trace) (charts:axis (- x 255) x 5 number->string)
                  (charts:axis 80 160 4 number->string) 'auto palette)])
    (charts:timeline 'pulse "Pulse" chart x (lambda (i) #f))))
(define (page state)
  (let ([x (car state)])
    (v:stack 'root 'start 'start
      (v:at 0 0 360 240 (if mixed? (mixed x) (timeline state)))
      (v:at 0 0 1 1 (v:canvas 'sample (lambda (tree node) (record! x)))))))
(v:run (cons 255 initial) update page)
