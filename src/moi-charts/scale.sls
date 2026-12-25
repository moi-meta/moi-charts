(library (moi-charts scale)
  (export series trace-points xy-segments nearest-index)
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
                (loop (cdr rest) (car p) '() (flush run out))))))))
