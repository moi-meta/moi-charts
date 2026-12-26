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
(define control? (equal? (getenv "MOI_CHART_CASE") "control"))
(define linked? (equal? (getenv "MOI_CHART_CASE") "linked"))
(define traces
  (and linked? (map (lambda (k)
                      (let ([r (scale:live-trace 65536)])
                        (do ([x (- 256 65536) (+ 1 x)]) ((= x 256) r)
                          (scale:push-sample! r x (+ 110 (mod (* k x) 31)))))) '(1 3))))
(define dispatched 0)
(define latencies '())
(define (p95-us times)
  (div (list-ref (list-sort < times) (div (* 95 (length times)) 100)) 1000))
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
          (begin (set! intervals (cons (- time previous) intervals))
                 (set! latencies (cons (- time dispatched) latencies)))
          (set! start-bytes (sstats-bytes (statistics))))
      (set! previous time)
      (set! previous-x x))))
(define (budget! name actual maximum)
  (when (and (equal? (getenv "MOI_CHART_BUDGET") "1") (> actual maximum))
    (error 'chart-budget "release regression" name actual maximum)))
(define (finish)
  (let* ([bytes (- (sstats-bytes (statistics)) start-bytes)]
         [ordered (list-sort < intervals)] [n (length ordered)])
    (when (zero? n) (error 'benchmark "No distinct paint intervals"))
    (when (< n 180) (error 'benchmark "incomplete frame sample" n))
    (budget! 'interval-us (p95-us ordered) 40000)
    (budget! 'dispatch-us (p95-us latencies) 16000)
    (budget! 'bytes/paint (div bytes n) (cond [control? 90000] [else 1100000]))
    (when (positive? builds) (budget! 'build-us (div construction (* 1000 builds)) 5000))
    (m:log-line (format "STREAM ~a paints p50 ~a us p95 ~a us >25ms ~a bytes/paint ~a"
      n (quotient (list-ref ordered (div n 2)) 1000)
      (quotient (list-ref ordered (div (* 95 n) 100)) 1000)
      (length (filter (lambda (ns) (> ns 25000000)) ordered))
      (div bytes n)))
    (when (or mixed? linked?)
      (m:log-line (format "~a ~a preparations, mean ~a us/build"
                          (cond [linked? "LINKED"] [styled? "STYLED"] [else "MIXED"]) builds (div construction (* 1000 builds)))))
    (m:log-line (format "STREAM timer dispatch to paint p95 ~a us" (p95-us latencies)))
    (when mixed?
      ;; Keep synthetic hit testing outside the measured frame loop.
      (let* ([scene (apply charts:prepare (mixed-clauses 460))]
             [hits (map (lambda (i)
                          (let* ([start (now)]
                                 [point (charts:locate scene 360 240 'ltr
                                          (+ 46 (mod (* 11 i) 264)) (+ 78 (mod i 90)))])
                            (unless point (error 'benchmark "lost hit"))
                            (- (now) start))) (iota 500))])
        (budget! 'pointer-us (p95-us hits) 1000)
        (m:log-line (format "STREAM 500 pointer queries p95 ~a us" (p95-us hits)))))
    (m:request-quit!)))
(define (update state event)
  (case (car event)
    [(start) (m:with-effects state (m:every 'ingest (/ 1.0 60)))]
    [(timer)
     (set! dispatched (now))
     (let ([x (+ 1 (car state))])
       (if (or (>= (length intervals) 180) (> x 780))
           (begin (finish) state)
           (if linked?
               (begin
                 (for-each (lambda (r k) (scale:push-sample! r x (+ 110 (mod (* k x) 31)))) traces '(1 3))
                 (cons x #f))
               (cons x (append-tick (cdr state) x)))))]
    [else state]))
(define (mixed-clauses x)
  (define (wave i) (+ 48 (* 30 (sin (* .18 (+ i x))))))
  (define (change i) (- (mod (+ i x) 19) 8))
  (append (list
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
      (charts:legend 'bottom))
      (if styled? (list (charts:y-axis 'right (charts:log-scale))) '())))
(define (mixed x)
  (define start (now))
  (define result (apply charts:chart 'mixed (mixed-clauses x)))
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
(define (linked x)
  (define start (now))
  (define limits (scale:zoom (list (- x 65535) x) (list (- x 65535) x) 2 1/2))
  (define cursor (- x 32768))
  (define (plot trace key name color)
    ;; Keep edge neighbours for clipping. Reinsert the shared raw sample
    ;; if neither the first/last nor the extrema survived at the cursor.
    (define (include ps)
      (cond [(or (null? ps) (< cursor (caar ps))) (cons (scale:trace-at trace cursor) ps)]
            [(= cursor (caar ps)) ps]
            [else (cons (car ps) (include (cdr ps)))]))
    (let* ([ps (include (scale:trace-window trace (car limits) (cadr limits) 96))]
           [series (charts:dataset name color ps 'linear)]
           [model (charts:plot (list series)
                    (charts:axis (- x 65535) x 5 number->string)
                    (charts:axis 100 150 4 number->string) 'auto palette)])
      (unless (= cursor (car (scale:trace-at trace cursor))) (error 'linked "lost cursor"))
      (charts:timeline key name (charts:viewport model (car limits) (cadr limits))
                       cursor (lambda (i) #f) (if (eq? key 'a) '(b) '(a)))))
  (define charts (v:stack 'pair 'start 'start
                   (v:at 0 0 360 160 (plot (car traces) 'a "Load" #x33ddee))
                   (v:at 0 162 360 160 (plot (cadr traces) 'b "Recovery" #x88ee22))))
  (when (>= x 280)
    (set! construction (+ construction (- (now) start)))
    (set! builds (+ 1 builds)))
  charts)
(define (page state)
  (let ([x (car state)])
    (v:stack 'root 'start 'start
      (cond [control? (v:at 0 0 360 240 (v:label 'value (number->string x)))]
            [linked? (v:at 0 0 360 322 (linked x))]
            [else (v:at 0 0 360 240 (if mixed? (mixed x) (timeline state)))])
      (v:at 0 0 1 1 (v:canvas 'sample (lambda (tree node) (record! x)))))))
(v:run (cons 255 initial) update page)
