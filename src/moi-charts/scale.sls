(library (moi-charts scale)
  (export series trace-points xy-segments nearest-index
          stream append-sample stream-samples zoom pan
          pinch prepare-trace trace-window trace-at live-trace push-sample!
          linear-ticks log-ticks calendar-ticks calendar-label)
  (import (chezscheme))

  (define (sample? n) (and (real? n) (finite? n)))
  (define (series values progress)
    (unless (and (sample? progress) (list? values)
                 (for-all (lambda (v) (and (sample? v) (>= v 0))) values))
      (error 'series "expected finite progress and nonnegative data"))
    (let ([high (fold-left max 0 values)] [t (min 1 (max 0 progress))])
      (map (lambda (v) (if (zero? high) 0 (* t (/ v high)))) values)))

  ;; Keep the extremes of each contiguous bucket in time order. The
  ;; selected point is always retained, even inside a dense bucket.
  (define (indices samples selected)
    (define last (- (vector-length samples) 1))
    (define stride (max 1 (div (+ last 78) 80)))
    (let loop ([i 1] [out '(0)])
      (if (>= i last) (reverse (cons last out))
          (let ([end (min (+ i stride) last)])
            (let scan ([j (+ i 1)] [low i] [high i])
              (if (= j end)
                  (let* ([a (min low high)] [b (max low high)]
                         [mid? (and selected (<= i selected) (< selected end)
                                    (not (= selected a)) (not (= selected b)))]
                         [rev (if (= a b) (list a) (list b a))])
                    (loop end (append (if mid? (sort > (cons selected rev)) rev) out)))
                  (let ([v (vector-ref samples j)])
                    (scan (+ j 1) (if (< v (vector-ref samples low)) j low)
                          (if (> v (vector-ref samples high)) j high)))))))))

  ;; Harmonic tangents vanish at extrema. Every segment stays inside
  ;; the bounds of its two samples, unlike an unconstrained cubic spline.
  (define (slope a b)
    (if (positive? (* a b)) (/ (* 2 a b) (+ a b)) 0))
  (define (curve v last steps)
    (define (delta i) (- (vector-ref v (+ i 1)) (vector-ref v i)))
    (define (tangent i)
      (cond [(zero? i) (delta 0)] [(= i last) (delta (- i 1))]
            [else (slope (delta (- i 1)) (delta i))]))
    (let loop ([i 0] [out '()])
      (if (= i last) (reverse (cons (list 1 (vector-ref v last)) out))
          (let ([y (vector-ref v i)] [d (delta i)] [m (tangent i)] [n (tangent (+ i 1))])
            (let segment ([j 0] [out out])
              (if (= j steps) (loop (+ i 1) out)
                  (let* ([t (/ j steps)] [s (- 1 t)]
                         [z (+ y (* t (+ (* t (+ 1 s s) d) (* s (- (* s m) (* t n))))))])
                    (segment (+ j 1) (cons (list (/ (+ i t) last) z) out)))))))))

  (define (trace-points values selected)
    (unless (and (list? values) (for-all sample? values)
                 (or (not selected)
                     (and (fixnum? selected) (<= 0 selected) (< selected (length values)))))
      (error 'trace-points "expected finite samples and #f or a valid zero-based index"))
    (cond
      [(null? values) '()]
      [(null? (cdr values)) '((1/2 1/2))]
      [else
       ;; Reduce before converting to exact numbers. Keep normalization
       ;; finite even if the difference spans both ends of flonum range.
       (let* ([last (- (length values) 1)]
              [v (list->vector values)]
              [keep (if (< last 80) (iota (+ last 1)) (indices v selected))]
              [ys (map (lambda (k) (exact (vector-ref v k))) keep)]
              [low (fold-left min (car ys) (cdr ys))]
              [high (fold-left max (car ys) (cdr ys))]
              [scaled (map (lambda (y) (if (= low high) 1/2 (/ (- y low) (- high low)))) ys)])
         (if (< last 80)
             (curve (list->vector scaled) last (min 14 (div 180 last)))
             (map (lambda (i y) (list (/ i last) y)) keep scaled)))]))

  ;; The caller prepares a sorted vector once. Search without copying it
  ;; or scanning the samples on every pointer event. Ties go left in time.
  (define (nearest-index xs x)
    (unless (and (vector? xs) (> (vector-length xs) 0) (sample? x))
      (error 'nearest-index "expected a nonempty sorted vector and finite coordinate"))
    (nearest-between xs x 0 (- (vector-length xs) 1)))
  (define (nearest-between xs x first last)
    (let loop ([lo first] [hi last])
      (if (< (- hi lo) 2)
          (if (<= (- x (vector-ref xs lo)) (- (vector-ref xs hi) x)) lo hi)
          (let ([mid (fxsra (fx+ lo hi) 1)])
            (if (< x (vector-ref xs mid)) (loop lo mid) (loop mid hi))))))

  ;; Work on each uninterrupted run. PCHIP's weighted harmonic derivative
  ;; respects unequal sample intervals. A turn gets zero tangent.
  (define (interpolate points mode)
    (define v (list->vector points))
    (define last (- (vector-length v) 1))
    (define (x i) (car (vector-ref v i)))
    (define (y i) (cadr (vector-ref v i)))
    (define (h i) (- (x (+ i 1)) (x i)))
    (define (d i) (/ (- (y (+ i 1)) (y i)) (h i)))
    (define (tangent i)
      (cond [(zero? i) (d 0)] [(= i last) (d (- i 1))]
            [else
             (let* ([prev (- i 1)] [a (d prev)] [b (d i)]
                    [w (+ (* 2 (h i)) (h prev))] [z (+ (h i) (* 2 (h prev)))])
               (if (positive? (* a b)) (/ (+ w z) (+ (/ w a) (/ z b))) 0))]))
    (define steps (min 12 (max 2 (div 180 (max 1 last)))))
    (let loop ([i 0] [out '()])
      (let ([out (cons (vector-ref v i) out)])
        (cond
          [(= i last) (reverse out)]
          [(eq? mode 'stepped)
           (loop (+ i 1) (cons (list (x (+ i 1)) (y i)) out))]
          [else
           (let* ([dx (h i)] [dy (- (y (+ i 1)) (y i))]
                  [m (* dx (tangent i))] [n (* dx (tangent (+ i 1)))])
             (let sample ([j 1] [out out])
               (if (= j steps) (loop (+ i 1) out)
                   ;; Preserve exact timestamps and exact-valued analytical
                   ;; callers. Display series already carry floating Y values.
                   (let* ([ratio (/ j steps)] [t (if (flonum? dy) (inexact ratio) ratio)] [s (- 1 t)]
                          [z (+ (y i) (* t (+ (* t (+ 1 s s) dy) (* s (- (* s m) (* t n))))))])
                     (sample (+ j 1) (cons (list (+ (x i) (* dx ratio)) z) out))))))]))))

  (define (xy-segments samples interpolation)
    (define (flush run out)
      (if (null? run) out
          (let ([points (reverse run)])
            (cons (if (eq? interpolation 'linear) points (interpolate points interpolation)) out))))
    (unless (and (list? samples) (memq interpolation '(linear stepped monotone)))
      (error 'xy-segments "expected a list and linear, stepped or monotone interpolation"))
    (let loop ([rest samples] [last #f] [run '()] [out '()])
      (if (null? rest) (reverse (flush run out))
          (let ([p (car rest)])
            (unless (and (list? p) (= (length p) 2) (sample? (car p))
                         (or (not last) (< last (car p))) (or (not (cadr p)) (sample? (cadr p))))
              (error 'xy-segments "expected strictly increasing finite (x y) pairs with #f for gaps" p))
            (if (cadr p)
                (loop (cdr rest) (car p) (cons (list (exact (car p)) (exact (cadr p))) run) out)
                (loop (cdr rest) (car p) '() (flush run out)))))))

  ;; Immutable, two-list queue. No timer owns the samples and old models
  ;; remain usable in a replay. Reversal happens at most once per sample.
  (define-record-type history (fields limit count last front back))
  (define (stream capacity)
    (unless (and (fixnum? capacity) (positive? capacity))
      (error 'stream "expected a positive capacity" capacity))
    (make-history capacity 0 #f '() '()))
  (define (append-sample history x y)
    (unless (and (history? history) (sample? x) (or (not y) (sample? y))
                 (or (not (history-last history)) (> x (history-last history))))
      (error 'append-sample "expected a newer finite X and finite Y or #f" x y))
    (let* ([limit (history-limit history)] [n (history-count history)]
           [front (history-front history)] [back (history-back history)]
           [p (list x y)])
      (cond [(< n limit) (make-history limit (+ n 1) x front (cons p back))]
            [(pair? front) (make-history limit limit x (cdr front) (cons p back))]
            [else (make-history limit limit x (cdr (reverse back)) (list p))])))
  (define (stream-samples history)
    (unless (history? history) (error 'stream-samples "expected a stream"))
    (map (lambda (p) (list (car p) (cadr p)))
         (append (history-front history) (reverse (history-back history)))))

  ;; Both windows are (low high). The datum under 'from' stays under 'to'
  ;; until a boundary is reached. Use the same rule for drag, zoom and pinch.
  (define (range? p)
    (and (list? p) (= (length p) 2) (for-all sample? p) (< (car p) (cadr p))))
  (define (pinch domain window factor from to)
    (unless (and (range? domain) (range? window)
                 (<= (car domain) (car window) (cadr window) (cadr domain))
                 (sample? factor) (positive? factor)
                 (for-all (lambda (p) (and (sample? p) (<= 0 p 1))) (list from to)))
      (error 'pinch "expected nested limits, positive magnification and unit anchors"))
    (let* ([a (exact (car domain))] [b (exact (cadr domain))]
           [x (exact (car window))] [dx (- (exact (cadr window)) x)]
           [span (- b a)]
           ;; Bound denominator growth when many fractional gestures accumulate.
           [quantum (/ span 1000000000)]
           [round-to (lambda (v) (if (< (denominator v) 1000000000) v (* quantum (round (/ v quantum)))))]
           [width (min span (max quantum (round-to (/ dx (exact factor)))))]
           [start (min (- b width) (max a (+ a (round-to (- (+ (- x a) (* dx (exact from)))
                                                          (* width (exact to)))))))])
      (list start (+ start width))))
  (define (zoom domain window factor anchor)
    (pinch domain window factor anchor anchor))
  (define (pan domain window delta)
    (unless (and (range? window) (sample? delta)) (error 'pan "expected limits and a finite offset"))
    (unless (and (range? domain) (<= (car domain) (car window) (cadr window) (cadr domain)))
      (error 'pan "expected a window inside the domain"))
    (let* ([width (- (exact (cadr window)) (exact (car window)))]
           [low (max (exact (car domain))
                  (min (- (exact (cadr domain)) width) (+ (exact (car window)) (exact delta))))])
      (list low (+ low width))))

  ;; A completed block stores source indices, never averaged values. A
  ;; block containing a gap must be visited sample by sample. A live trace
  ;; mirrors its ring so even a wrapped time window stays contiguous.
  (define-record-type indexed-trace
    (fields (immutable points trace-points-vector) xs extrema capacity (mutable start) (mutable count)))
  (define block 64)
  (define (new-trace size capacity)
    (make-indexed-trace (make-vector size #f) (make-vector size #f)
      (make-vector (div size block) #f) capacity 0 0))
  (define (write-point! trace i point)
    (define v (trace-points-vector trace))
    (define (value i) (let ([p (vector-ref v i)]) (and p (cadr p))))
    (vector-set! v i point)
    (vector-set! (indexed-trace-xs trace) i (car point))
    (when (= (mod (+ i 1) block) 0)
      (let ([start (- (+ i 1) block)])
        (vector-set! (indexed-trace-extrema trace) (div i block)
          (let loop ([j start] [lo start] [hi start])
            (cond [(> j i) (cons lo hi)]
                  [(not (value j)) #f]
                  [else (loop (+ j 1)
                              (if (< (value j) (value lo)) j lo)
                              (if (> (value j) (value hi)) j hi))]))))))
  (define (prepare-trace samples)
    (unless (and (pair? samples) (list? samples))
      (error 'prepare-trace "expected at least one observation"))
    (let* ([n (length samples)] [trace (new-trace n #f)])
      (let loop ([xs samples] [last #f] [i 0])
        (unless (null? xs)
          (let ([p (car xs)])
            (unless (and (list? p) (= 2 (length p)) (sample? (car p))
                         (or (not last) (< last (car p)))
                         (or (not (cadr p)) (sample? (cadr p))))
              (error 'prepare-trace "expected increasing finite (x y) pairs with #f for gaps" p))
            (write-point! trace i (list (car p) (cadr p)))
            (loop (cdr xs) (car p) (+ i 1)))))
      (indexed-trace-count-set! trace n)
      trace))
  (define (live-trace capacity)
    (unless (and (fixnum? capacity) (<= 1 capacity 1048576))
      (error 'live-trace "expected capacity from 1 to 1048576"))
    (new-trace (* capacity 2) capacity))
  (define (push-sample! trace x y)
    (unless (and (indexed-trace? trace) (indexed-trace-capacity trace)
                 (sample? x) (or (not y) (sample? y)))
      (error 'push-sample! "expected a live trace, finite timestamp and finite value or #f"))
    (let* ([size (indexed-trace-capacity trace)] [n (indexed-trace-count trace)]
           [first (indexed-trace-start trace)] [i (mod (+ first n) size)] [p (list x y)])
      (when (and (> n 0) (<= x (vector-ref (indexed-trace-xs trace) (- (+ first n) 1))))
        (error 'push-sample! "timestamps must increase" x))
      (write-point! trace i p)
      (write-point! trace (+ size i) p)
      (if (< n size) (indexed-trace-count-set! trace (+ 1 n))
          (indexed-trace-start-set! trace (mod (+ first 1) size)))
      (indexed-trace-count trace)))
  (define (trace-index trace x)
    (let* ([start (indexed-trace-start trace)] [n (indexed-trace-count trace)])
      (nearest-between (indexed-trace-xs trace) x start (- (+ start n) 1))))
  (define (trace-at trace x)
    (unless (and (indexed-trace? trace) (sample? x))
      (error 'trace-at "expected a trace and finite coordinate"))
    (and (positive? (indexed-trace-count trace))
         (let ([p (vector-ref (trace-points-vector trace) (trace-index trace x))])
           (list (car p) (cadr p)))))
  (define (trace-window trace low high buckets)
    (unless (and (indexed-trace? trace) (sample? low) (sample? high) (< low high)
                 (fixnum? buckets) (<= 1 buckets 16384))
      (error 'trace-window "expected a trace, increasing bounds and 1 to 16384 buckets"))
    (if (zero? (indexed-trace-count trace)) '()
    (let* ([raw (trace-points-vector trace)] [xs (indexed-trace-xs trace)]
           [origin (indexed-trace-start trace)] [last (- (+ origin (indexed-trace-count trace)) 1)]
           [l (trace-index trace low)] [r (trace-index trace high)]
           [start (if (> (vector-ref xs l) low) (max origin (- l 1)) l)]
           [end (if (< (vector-ref xs r) high) (min last (+ 1 r)) r)]
           [out '()] [first #f] [mn #f] [mx #f] [tail #f]
           [narrow? (> (- end start) (* 4 buckets))]
           [step (/ (- (exact high) (exact low)) buckets)]
           [boundary low] [column 0])
      (define (emit i)
        (let ([p (vector-ref raw i)]) (set! out (cons (list (car p) (cadr p)) out))))
      (define (y i) (cadr (vector-ref raw i)))
      (define (flush)
        (when first
          (emit first)
          (let ([a (min mn mx)] [b (max mn mx)])
            (when (< first a tail) (emit a))
            (when (and (not (= a b)) (< first b tail)) (emit b)))
          (unless (= first tail) (emit tail))
          (set! first #f)))
      (let loop ([i start])
        (unless (> i end)
          (let ([x (vector-ref xs i)])
            (cond
              [(or (not narrow?) (< x low) (> x high) (not (y i)))
               (flush)
               (when (or (y i) (null? out) (cadar out)) (emit i))
               (loop (+ i 1))]
              [else
               (when (and (>= x boundary) (< column buckets))
                 (flush)
                 (set! column (min buckets (+ column 1)))
                 (set! boundary (+ (exact low) (* column step)))
                 (when (and (>= x boundary) (< column buckets))
                   (set! column (min buckets (+ 1 (floor (/ (- (exact x) (exact low)) step)))))
                   (set! boundary (+ (exact low) (* column step)))))
               (unless first (set! first i) (set! mn i) (set! mx i))
               (let* ([last-in-block (+ i (- block 1))]
                      [pair (and (zero? (mod i block)) (<= last-in-block end)
                                 (< (vector-ref xs last-in-block) boundary)
                                 (vector-ref (indexed-trace-extrema trace) (div i block)))]
                      [a (if pair (car pair) i)] [b (if pair (cdr pair) i)])
                 (when (< (y a) (y mn)) (set! mn a))
                 (when (> (y b) (y mx)) (set! mx b))
                 (set! tail (if pair last-in-block i))
                 (loop (+ tail 1)))]))))
      (flush)
      (reverse out))))

  ;; Keep steps exact so a large offset cannot swallow a small interval.
  (define (tick-range who lo hi count)
    (unless (and (sample? lo) (sample? hi) (<= lo hi)
                 (fixnum? count) (<= 1 count 64))
      (error who "expected ordered finite limits and 1 to 64 intervals" lo hi count)))
  (define (decade x)
    (define guess (- (string-length (number->string (numerator x)))
                     (string-length (number->string (denominator x)))))
    (if (< x (expt 10 guess)) (- guess 1) guess))
  (define (regular lo hi step)
    (let* ([first (floor (/ lo step))] [last (max (+ first 1) (ceiling (/ hi step)))])
      (map (lambda (k) (* (+ first k) step)) (iota (+ 1 (- last first))))))
  (define (linear-ticks low high intervals)
    (tick-range 'linear-ticks low high intervals)
    (let* ([lo (exact low)] [hi (exact high)]
           [span (if (= lo hi) (if (= hi 0) 1 (/ (abs hi) 2)) (- hi lo))]
           [target (/ span intervals)] [unit (expt 10 (decade target))]
           [step (* unit (find (lambda (m) (>= (* unit m) target)) '(1 2 5/2 5 10)))])
      (if (= lo hi) (regular (- lo (/ span 2)) (+ hi (/ span 2)) step)
          (regular lo hi step))))
  (define (log-ticks low high intervals)
    (tick-range 'log-ticks low high intervals)
    (unless (> low 0) (error 'log-ticks "logarithms require positive values" low))
    (let* ([a (decade (exact low))] [b (decade (exact high))]
           [last (max (+ a 1) (if (= high (expt 10 b)) b (+ 1 b)))]
           [step (max 1 (ceiling (/ (- last a) intervals)))])
      (if (and (= last (+ a 1)) (>= intervals 3))
          (map (lambda (n) (* n (expt 10 a))) '(1 2 5 10))
          (map (lambda (i) (expt 10 (min last (+ a (* step i)))))
               (iota (+ 1 (ceiling (/ (- last a) step))))))))

  ;; UTC Gregorian calendar. Avoid host time zones and the Windows CRT's
  ;; narrower time_t range. Day zero is 1970-01-01, a Thursday.
  (define (year-start y)
    (let ([n (- y 1)])
      (+ (* 365 n) (div n 4) (- (div n 100)) (div n 400) -719162)))
  (define (month-day y m)
    (+ (year-start y) (vector-ref '#(0 31 59 90 120 151 181 212 243 273 304 334) (- m 1))
       (if (and (> m 2) (= 366 (- (year-start (+ y 1)) (year-start y)))) 1 0)))
  (define (civil seconds use)
    (let* ([days (div seconds 86400)]
           [estimate (+ 1 (div (* 400 (+ days 719162)) 146097))]
           [year (cond [(> (year-start estimate) days) (- estimate 1)]
                       [(<= (year-start (+ estimate 1)) days) (+ 1 estimate)]
                       [else estimate])])
      (let loop ([month 12])
        (let ([delta (- days (month-day year month))])
          (if (< delta 0) (loop (- month 1)) (use year month (+ 1 delta)))))))
  (define (timestamp? n)
    (and (integer? n) (exact? n) (<= -62135596800 n 253402300799)))
  (define (calendar-label seconds)
    (unless (timestamp? seconds) (error 'calendar-label "expected whole UTC seconds in years 1 through 9999"))
    (civil seconds
      (lambda (y m d)
        (let ([date (format "~4,'0d-~2,'0d-~2,'0d" y m d)])
          (if (zero? (mod seconds 86400)) date
              (format "~a ~2,'0d:~2,'0d:~2,'0d" date (mod (div seconds 3600) 24)
                      (mod (div seconds 60) 60) (mod seconds 60)))))))
  (define (calendar-ticks low high unit intervals)
    (define (month-index t)
      (civil t (lambda (y m d) (+ (* 12 (- y 1)) (- m 1)))))
    (define (from-month n)
      (* 86400 (month-day (+ (div n 12) 1) (+ (mod n 12) 1))))
    (tick-range 'calendar-ticks low high intervals)
    (unless (and (timestamp? low) (timestamp? high))
      (error 'calendar-ticks "expected whole UTC seconds in years 1 through 9999"))
    (let* ([target (/ (- high low) intervals)]
           [multiple (if (eq? unit 'auto)
                         (or (find (lambda (step) (>= step target))
                               '(1 5 15 30 60 300 900 1800 3600 10800 21600 43200 86400 604800))
                             (if (< target 24192000) 'month 'year))
                         (case unit [(second) 1] [(minute) 60] [(hour) 3600] [(day) 86400]
                           [(week) 604800] [(month year) unit]
                           [else (error 'calendar-ticks "unsupported calendar unit" unit)]))]
           [monthly? (symbol? multiple)]
           [origin (if (eqv? multiple 604800) -259200 0)]
           [start (if monthly? (month-index low) (- low origin))]
           [end (if monthly? (let ([m (month-index high)]) (if (= high (from-month m)) m (+ m 1)))
                    (- high origin))]
           [stride (case multiple [(month) 1] [(year) 12] [else multiple])]
           [needed (max 1 (ceiling (/ (- end start) intervals stride)))]
           [factor (if (eq? multiple 'month)
                       (or (find (lambda (x) (>= x needed)) '(1 2 3 6 12)) needed) needed)]
           [offset (if (eq? multiple 'year) 12 0)]
           [points (map (lambda (k)
                          (min 253402300799 (max -62135596800
                            (if monthly? (from-month (- k offset)) (+ origin k)))))
                     (regular (+ start offset) (+ end offset) (* stride factor)))])
      points))
)
