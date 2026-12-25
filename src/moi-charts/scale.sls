(library (moi-charts scale)
  (export series trace-points xy-segments nearest-index
          stream append-sample stream-samples zoom pan
          pinch prepare-trace trace-window)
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
    (let loop ([lo 0] [hi (- (vector-length xs) 1)])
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
                   (let* ([t (/ j steps)] [s (- 1 t)]
                          [z (+ (y i) (* t (+ (* t (+ 1 s s) dy) (* s (- (* s m) (* t n))))))])
                     (sample (+ j 1) (cons (list (+ (x i) (* dx t)) z) out))))))]))))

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

  ;; Index once. Each viewport scans only visible samples plus one neighbor
  ;; per edge. Sparse gaps are retained as separators, never averaged in.
  (define-record-type indexed-trace (fields (immutable points trace-points-vector) xs))
  (define (prepare-trace samples)
    (unless (and (pair? samples) (list? samples))
      (error 'prepare-trace "expected at least one observation"))
    (let ([last #f] [points '()])
      (for-each (lambda (p)
                 (unless (and (list? p) (= 2 (length p)) (sample? (car p))
                              (or (not last) (< last (car p)))
                              (or (not (cadr p)) (sample? (cadr p))))
                   (error 'prepare-trace "expected increasing finite (x y) pairs with #f for gaps" p))
                 (set! last (car p))
                 (set! points (cons (list (car p) (cadr p)) points))) samples)
      (make-indexed-trace (list->vector (reverse points)) (list->vector (map car samples)))))
  (define (trace-window trace low high buckets)
    (unless (and (indexed-trace? trace) (sample? low) (sample? high) (< low high)
                 (fixnum? buckets) (<= 1 buckets 16384))
      (error 'trace-window "expected a trace, increasing bounds and 1 to 16384 buckets"))
    (let* ([raw (trace-points-vector trace)] [xs (indexed-trace-xs trace)]
           [last (- (vector-length xs) 1)]
           [l (nearest-index xs low)] [r (nearest-index xs high)]
           [start (if (> (vector-ref xs l) low) (max 0 (- l 1)) l)]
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
      (do ([i start (+ i 1)]) ((> i end))
        (let ([x (vector-ref xs i)])
          (cond
            [(or (not narrow?) (< x low) (> x high) (not (y i)))
             (flush)
             (when (or (y i) (null? out) (cadar out)) (emit i))]
            [else
             (when (and (>= x boundary) (< column buckets))
               (flush)
               (set! column (min buckets (+ column 1)))
               (set! boundary (+ (exact low) (* column step)))
               (when (and (>= x boundary) (< column buckets))
                 (set! column (min buckets (+ 1 (floor (/ (- (exact x) (exact low)) step)))))
                 (set! boundary (+ (exact low) (* column step)))))
             (unless first (set! first i) (set! mn i) (set! mx i))
             (when (< (y i) (y mn)) (set! mn i))
             (when (> (y i) (y mx)) (set! mx i))
             (set! tail i)])))
      (flush)
      (reverse out)))
)
