(library (moi-charts scale)
  (export series trace-points)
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
             (map (lambda (i y) (list (/ i last) y)) keep scaled)))])))
