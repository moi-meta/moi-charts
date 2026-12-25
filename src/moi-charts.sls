(library (moi-charts)
  (export bars line sparkline series area
          trend columns layer stacked-bars gauge palette inspection
          dataset axis plot readout timeline)
  (import (chezscheme) (moi-charts scale) (prefix (moi theme) theme/)
          (prefix (moi canvas) canvas/) (prefix (moi layout) layout/)
          (prefix (moi view) view/) (prefix (moi motion) motion/))

  (define bounds layout/bounds)
  (define pi (acos -1))
  (define (clamp x low high) (max low (min x high)))
  (define (color? v) (and (fixnum? v) (<= 0 v #xffffff)))
  (define (text? v) (and (string? v) (<= 1 (string-length v) 8192)
                         (not (memv #\nul (string->list v)))))
  (define (tile x y w h radius paint)
    (when (and (> w 0) (> h 0))
      (canvas/rounded-rect (bounds x y w h) (min radius (* .5 w) (* .5 h)) paint)))
  (define (dot x y r paint) (tile (- x r) (- y r) (+ r r) (+ r r) r paint))
  ;; Keep the public line painter usable for arbitrarily long sequences.
  ;; Share the last point when a trace exceeds the native batch limit.
  (define (path points width paint)
    (let loop ([xs points] [count 0] [out '()])
      (cond [(null? xs) (when (> count 1) (canvas/polyline (reverse out) width paint))]
            [(= count 512) (canvas/polyline (reverse out) width paint)
                           (loop xs 1 (list (car out)))]
            [else (loop (cdr xs) (+ count 1) (cons (car xs) out))])))
  (define (rise p)
    (unless (and (real? p) (finite? p)) (error 'charts "expected finite progress"))
    (clamp p 0 1))

  ;; Existing zero-based painters accept a solid color or canvas paint.
  (define (bars values area paint progress)
    (let ([heights (series values progress)])
      (unless (null? heights)
        (let* ([dx (/ (layout/width area) (length heights))]
               [bottom (+ (layout/y area) (layout/height area))])
          (let loop ([xs heights] [x (+ (layout/x area) (* dx .16))])
            (unless (null? xs)
              (let ([h (* (car xs) (layout/height area))])
                (tile x (- bottom h) (* .68 dx) h (min 7 (* .24 dx)) paint))
              (loop (cdr xs) (+ x dx))))))))
  (define (line values area paint progress)
    (let* ([xs (series values progress)] [last (- (length xs) 1)]
           [w (layout/width area)] [h (layout/height area)])
      (when (and (> last 0) (> w 2) (> h 2))
        (path (map (lambda (i v)
                     (list (+ (layout/x area) 1 (* (- w 2) (/ i last)))
                           (+ (layout/y area) 1 (* (- h 2) (- 1 v)))))
                   (iota (+ last 1)) xs) 2 paint))))

  (define (mix a b amount)
    (define (channel bit)
      (define (read color) (bitwise-bit-field color bit (+ 8 bit)))
      (let ([v (+ (read a) (* amount (- (read b) (read a))))])
        (bitwise-arithmetic-shift-left (exact (round v)) bit)))
    (bitwise-ior (channel 0) (channel 8) (channel 16)))
  (define (fade color surface)
    ;; Use vertex colors on known surfaces. This avoids texture interpolation
    ;; seams along long, nearly flat triangles on the software renderer.
    (if surface
        (canvas/linear-gradient 'vertical (mix surface color .28) surface)
        (canvas/linear-gradient 'vertical
          (list (list 0 color .28) (list .62 color .09) (list 1 color 0)))))
  (define (draw-trace points rect paint fill width progress)
    (let* ([w (layout/width rect)] [h (layout/height rect)]
           [base (+ (layout/y rect) h)] [r (* .5 width)]
           [coords (map (lambda (p)
                          (list (+ (layout/x rect) r (* (- w width) (car p)))
                                (- base r (* (- h width) progress (cadr p)))))
                        points)])
      (when (and (> w width) (> h width) (pair? coords))
        (if (null? (cdr coords))
            (dot (caar coords) (cadar coords) r paint)
            (begin
              ;; Close below the lowest sample so zeros never touch
              ;; the closing edge. One contiguous gradient under the curve.
              (when fill
                (canvas/fill-path
                  (cons (list (caar coords) base)
                    (append coords (list (list (caar (reverse coords)) base)))) fill))
              (path coords width paint))))))
  (define (sparkline values area paint progress)
    (draw-trace (trace-points values #f) area paint #f 2 (rise progress)))
  (define area
    (case-lambda
      [(values rect color progress) (area values rect color progress #f)]
      [(values rect color progress surface)
       (draw-trace (trace-points values #f) rect color (fade color surface) 2.5 (rise progress))]))

  ;; A palette does not change the surrounding view theme. The app supplies
  ;; a matching surface and its own formatter for units and localization.
  (define-record-type colors (fields surface ink muted accent formatter font tooltip activate))
  (define palette
    (case-lambda
      [(surface ink muted accent formatter) (palette surface ink muted accent formatter #f)]
      [(surface ink muted accent formatter font)
       (unless (and (for-all color? (list surface ink muted accent))
                    (procedure? formatter) (or (not font) (text? font) (theme/font-family? font)))
         (error 'palette "expected RGB colors, formatter and optional font asset"))
       (make-colors surface ink muted accent formatter font #f #f)]))
  (define (plain v) (number->string (if (integer? v) (exact v) (inexact v))))
  (define night (palette #x1a1d29 #xf8f9ff #xa8adbd #xc6fa55 plain))
  (define (formatted style v)
    (let ([text ((colors-formatter style) v)])
      (unless (text? text) (error 'charts "formatter must return a nonempty string"))
      text))
  (define (center style text x y size color weight limit)
    (let* ([font (colors-font style)] [fitted (canvas/fit-text text size font limit weight)]
           [b (canvas/measure-text size fitted font weight)])
      (unless (string=? fitted "")
        (canvas/label (- x (* .5 (layout/width b))) (- y (* .5 (layout/height b)))
                      size color fitted font weight))))
  (define (cursor-badge style label x w)
    (let* ([size 14] [font (colors-font style)]
           [label (canvas/fit-text label size font (- w 28) 'semibold)]
           [width (min (- w 6) (+ 22 (layout/width (canvas/measure-text size label font 'semibold))))]
           [left (clamp (- x (* .5 width)) 3 (- w width 3))])
      (tile left 3 width 26 10 (colors-accent style))
      (center style label (+ left (* .5 width)) 16 size (colors-surface style) 'semibold (- width 14))))
  (define (category-axis style labels selected x-at w h)
    (let* ([n (vector-length labels)] [last (- n 1)]
           [skip (max 1 (exact (ceiling (/ (* 44 last) (- w 32)))))]
           [spacing (/ (* skip (- w 32)) (max last 1))]
           [limit (if (= n 1) (- w 6) (min 82 (- spacing 5) (* .65 (+ spacing 8))))])
      (do ([i 0 (+ i skip)]) ((>= i n))
        (let* ([text (vector-ref labels i)] [highlight (= selected i)]
               [half (* .5 (min limit (layout/width
                              (canvas/measure-text 14 text (colors-font style) 'medium))))])
          (center style text (clamp (x-at i) (+ half 2) (- w half 2)) (- h 13) 14
            (if highlight (colors-ink style) (colors-muted style)) 'medium limit)))))
  (define (point-x w n rtl?)
    (lambda (i)
      (let ([p (if (= n 1) .5 (/ i (- n 1)))])
        (+ 16 (* (- w 32) (if rtl? (- 1 p) p))))))
  (define (check-input who name labels count selected change style)
    (unless (and (colors? style) (text? name) (list? labels)
                 (= count (length labels)) (for-all text? labels)
                 (fixnum? selected) (<= 0 selected (max 0 (- count 1))) (procedure? change))
      (error who "expected name, matching labels, valid index, change callback and palette")))
  ;; The palette may supply application formatting and tap behavior. Keep the
  ;; temporary cursor out of the model, including during animated reflow.
  (define (inspection style tooltip activate)
    (unless (and (colors? style) (or (not tooltip) (procedure? tooltip))
                 (or (not activate) (procedure? activate)))
      (error 'inspection "expected palette, tooltip and activation callbacks or #f"))
    (make-colors (colors-surface style) (colors-ink style) (colors-muted style)
                 (colors-accent style) (colors-formatter style) (colors-font style)
                 tooltip activate))
  (define (tip style index label part value)
    (let ([custom (colors-tooltip style)])
      (let ([s (if custom (custom index label part value)
                   (string-append label "  " (if part (string-append part "  ") "")
                                  (formatted style value)))])
        (unless (text? s) (error 'inspection "tooltip must return a nonempty string"))
        s)))
  (define (nearest n x-at x)
    (if (< n 2) 0
        (let ([left (x-at 0)] [right (x-at (- n 1))])
          (if (= left right) 0
              (exact (round (* (- n 1) (clamp (/ (- x left) (- right left)) 0 1))))))))
  (define (inspector key name labels selected change style value description resolve draw)
    (let* ([n (vector-length labels)] [live? (> n 1)]
           [tag (if (zero? n) "No data" (vector-ref labels selected))]
           [say (if (zero? n) tag (string-append tag ", " description))]
           [control (if live?
                        (view/slider key name selected 0 (- n 1) 1 change)
                        (view/label key (string-append name ", " say)))])
      (define (scale node w) (point-x w n (eq? (view/node-direction node) 'rtl)))
      (define (tap node x y)
        (let* ([box (view/node-bounds node)] [w (layout/width box)] [h (layout/height box)]
               [x-at (scale node w)] [i (nearest n x-at x)] [activate (colors-activate style)])
          (if (and activate (>= w 76) (>= h 92))
              (let-values ([(part amount) (resolve node w h x-at i x y)])
                (activate i (vector-ref labels i) (and part (band-name part)) amount))
              (change i))))
      (view/paint-local (tree node w h)
        (view/size #f 192
          (view/animate 'inspection selected (motion/tween .15 'ease-out)
            (cond [live? (view/on-point tap
                           (view/track-pointer
                             (view/accessible-description say (view/pointer-style 'grab control))))]
                  [(positive? n) (view/track-pointer control)]
                  [else control])))
        (when (and (> w 0) (> h 0))
          (canvas/with ([clip (view/node-bounds node)])
            (cond
              [(or (= n 0) (< w 76) (< h 92))
               (center style say (* .5 w) (* .5 h) 12 (colors-muted style) 'normal w)]
              [else
               (let* ([active (view/interaction tree node)] [x-at (scale node w)]
                      [p (view/local-pointer tree node)]
                      [i (if p (nearest n x-at (car p)) selected)]
                      [index (if p i (clamp (view/animated node 'inspection) 0 (- n 1)))])
                 (when (eq? active 'focus)
                   (tile 0 0 w h 14 (colors-accent style))
                   (tile 2 2 (- w 4) (- h 4) 12 (colors-surface style)))
                 (let-values ([(part amount) (if p (resolve node w h x-at i (car p) (cadr p))
                                                  (values #f #f))])
                   (draw node w h x-at index active i p part)
                   (category-axis style labels i x-at w h)
                   (cursor-badge style
                     (cond [p (tip style i (vector-ref labels i) (and part (band-name part)) amount)]
                           [(> n (/ w 38)) (string-append tag "  " value)]
                           [else value])
                     (x-at i) w)))]))))))

  (define (trend-view key name labels samples selected change style)
    (check-input 'trend name labels (length samples) selected change style)
    (let* ([n (length samples)] [data (list->vector labels)]
           [points (trace-points samples (and (> n 0) selected))]
           [color (colors-accent style)] [fill (fade color (colors-surface style))]
           [value (if (zero? n) "" (formatted style (list-ref samples selected)))]
           [raw (list->vector samples)]
           [low (if (zero? n) 0 (exact (fold-left (lambda (a b) (if (< b a) b a)) (car samples) (cdr samples))))]
           [high (if (zero? n) 0 (exact (fold-left (lambda (a b) (if (> b a) b a)) (car samples) (cdr samples))))])
      (inspector key name data selected change style value value
        (lambda (node w h x-at i x y) (values #f (vector-ref raw i)))
        (lambda (node w h x-at index active cursor point part)
          (let* ([height (- h 85)] [x (x-at cursor)]
                 [level (if (= low high) .5 (/ (- (exact (vector-ref raw cursor)) low) (- high low)))]
                 [y (- h 38 (* level height))] [muted (colors-muted style)]
                 [rtl? (> (x-at 0) (x-at (- n 1)))])
            (when (> n 1)
              (draw-trace (if rtl? (reverse (map (lambda (p) (list (- 1 (car p)) (cadr p))) points)) points)
                     (bounds 14.5 45.5 (- w 29) (+ 3 height)) color fill 3 1))
            (canvas/with ([opacity .16])
              (do ([j 0 (+ j 1)]) ((> j 3))
                (tile 16 (+ 47 (* (/ j 3) height)) (- w 32) 1 0 muted))
              (when (<= 2 n (/ w 38))
                (do ([i 0 (+ i 1)]) ((= i n))
                  (tile (x-at i) 47 1 height 0 muted))))
            (canvas/with ([opacity .57])
              (canvas/line x 32 x (- h 31) 1.2 color)
              (when point (canvas/line 16 y (- w 16) y 1 color)))
            (canvas/with ([opacity (if (eq? active 'idle) .04 .10)])
              (tile (- (x-at index) 8) 34 16 (- h 65) 8 color))
            (canvas/with ([opacity .22])
              (dot x y (case active [(pressed) 14] [(hover focus) 12] [else 10]) color))
            (dot x y 6.5 (colors-surface style))
            (dot x y 4.5 color))))))
  (define trend
    (case-lambda
      [(key name labels values selected change)
       (trend-view key name labels values selected change night)]
      [(key name labels values selected change style)
       (trend-view key name labels values selected change style)]))

  (define-record-type band (fields name color samples))
  (define (layer name color values)
    (unless (and (text? name) (color? color) (list? values)
                 (for-all (lambda (v) (and (real? v) (finite? v) (>= v 0))) values))
      (error 'layer "expected name, RGB color and finite nonnegative samples"))
    (make-band name color (list->vector values)))
  (define flow (motion/tween .28 'ease-out))
  (define channels (list->vector (map (lambda (i) (gensym "bar")) (iota 64))))
  (define (stack-view key name labels layers selected change style single?)
    (define n (length labels))
    (define (value b i) (vector-ref (band-samples b) i))
    (check-input 'stacked-bars name labels n selected change style)
    (unless (and (list? layers) (pair? layers)
                 (for-all (lambda (b) (and (band? b) (= (vector-length (band-samples b)) n))) layers))
      (error 'stacked-bars "expected one or more layers matching the labels"))
    (let* ([totals (map (lambda (i) (apply + (map (lambda (b) (value b i)) layers))) (iota n))]
           [sums (list->vector totals)] [high (fold-left max 0 totals)]
           [count (* n (length layers))]
           [smooth? (<= count (vector-length channels))]
           [total (if (= n 0) "" (formatted style (list-ref totals selected)))]
           [describe (if (or single? (= n 0)) total
                         (apply string-append total
                           (map (lambda (b)
                                  (string-append ", " (band-name b) " "
                                    (formatted style (value b selected)))) layers)))])
      (define (ratio b i) (if (zero? high) 0 (/ (value b i) high)))
      ;; Use the same tween for each part so a stack cannot overflow
      ;; during a reversal. Large tables avoid per-element tracks.
      (define (with-bars el)
        (if (not smooth?) el
            (let rows ([bs layers] [j 0] [el el])
              (if (null? bs) el
                  (let columns ([i 0] [el el])
                    (if (= i n) (rows (cdr bs) (+ j n) el)
                        (columns (+ i 1)
                          (view/animate (vector-ref channels (+ j i))
                            (ratio (car bs) i) flow el))))))))
      ;; Walk exactly the same rounded, animated geometry when painting
      ;; and picking. No retained rectangles or screen-space hit caches.
      (define (bar-width w)
        (let ([step (/ (- w 32) (max 1 (- n 1)))])
          (if single? (min 26 (* .54 step)) (min 17 (* .44 step)))))
      (define (each-part node w h x-at i visit)
        (let* ([span (- h 72)] [bottom (- h 32)] [bar (bar-width w)] [left (- (x-at i) (* .5 bar))])
          (let loop ([bs layers] [j i] [y bottom])
            (and (pair? bs)
                 (let* ([b (car bs)]
                        [level (if smooth? (view/animated node (vector-ref channels j)) (ratio b i))]
                        [size (* span level)] [top (- y size)]
                        [height (- size (if (= y bottom) 0 (min (* size .1) 2)))]
                        [radius (min (* .5 bar) (* .5 height)
                                     (cond [single? (* .5 bar)] [(null? (cdr bs)) 7] [else 2]))])
                   (or (and (> height 0) (visit b left top bar height radius))
                       (loop (cdr bs) (+ j n) top)))))))
      (define (resolve node w h x-at i x y)
        (let ([b (and (not single?)
                      (each-part node w h x-at i
                        (lambda (b left top bar height r)
                          (let ([dx (- x (clamp x (+ left r) (- (+ left bar) r)))]
                                [dy (- y (clamp y (+ top r) (- (+ top height) r)))])
                            (and (<= (+ (* dx dx) (* dy dy)) (* r r)) b)))))])
          (values b (if b (value b i) (vector-ref sums i)))))
      (unless (finite? high) (error 'stacked-bars "nonfinite column total"))
      (with-bars
        (inspector key name (list->vector labels) selected change style total describe resolve
          (lambda (node w h x-at index active cursor point part)
            (let* ([span (- h 72)] [bar (bar-width w)] [guide (colors-muted style)])
              (do ([i 0 (+ i 1)]) ((= i n))
                (let* ([x (x-at i)] [left (- x (* .5 bar))]
                       [strength (max 0 (- 1 (abs (- i index))))]
                       [track (mix (colors-surface style) guide
                                (+ .10 (* strength (if (eq? active 'idle) .09 .20))))])
                  (tile left 40 bar span (* .5 bar) track)
                  (each-part node w h x-at i
                    (lambda (b left top bar height radius)
                      (let ([opacity (if (and part (= i cursor) (not (eq? part b)))
                                         .42 (+ .83 (* .17 strength)))])
                        (tile left top bar height radius (mix track (band-color b) opacity)))
                      #f))))))))))
  (define stacked-bars
    (case-lambda
      [(key name labels layers selected change)
       (stack-view key name labels layers selected change night #f)]
      [(key name labels layers selected change style)
       (stack-view key name labels layers selected change style #f)]))
  (define columns
    (case-lambda
      [(key name labels values selected change)
       (columns key name labels values selected change night)]
      [(key name labels values selected change style)
       (unless (colors? style) (error 'columns "expected a chart palette"))
       (stack-view key name labels (list (layer name (colors-accent style) values))
                   selected change style #t)]))

  (define (goal-view key name value goal style)
    (unless (and (colors? style) (text? name) (real? value) (finite? value) (>= value 0)
                 (real? goal) (finite? goal) (> goal 0))
      (error 'gauge "expected a name, nonnegative amount, positive goal and palette"))
    (let* ([p (if (>= value goal) 1 (/ value goal))]
           [caption (string-append (formatted style value) " / " (formatted style goal))]
           [accent (colors-accent style)])
      (view/paint-local (tree node w h)
        (view/size #f 192
          (view/animate 'completion p (motion/tween .42 'ease-out)
            (view/track-pointer (view/accessible-description caption (view/progress-bar key name p)))))
        (when (and (>= w 48) (>= h 36))
          (let* ([f (clamp (view/animated node 'completion) 0 1)]
                 [radius (min (* .43 w) (* .78 h))]
                 [weight (* .16 radius)] [cx (* .5 w)] [cy (* .5 (+ h radius))]
                 [percent (format "~a%" (exact (round (* 100 f))))]
                 [room (* 1.33 radius)]
                 [point (view/local-pointer tree node)]
                 [hover? (and point (layout/in-arc? cx cy radius pi (* 2 pi) (+ weight 8)
                                                   (car point) (cadr point)))])
            (canvas/with ([clip (view/node-bounds node)])
              (canvas/arc cx cy radius pi (* 2 pi) weight
                (mix (colors-surface style) (colors-muted style) .16))
              (canvas/arc cx cy radius pi (* pi (+ 1 f)) weight accent)
              (when (> f 0)
                (dot (- cx (* radius (cos (* pi f)))) (- cy (* radius (sin (* pi f))))
                  (* .33 weight) (colors-surface style)))
              (center style percent cx (- cy (* .53 radius)) (min 56 (* .32 radius))
                (colors-ink style) 'semibold room)
              (when (>= radius 58)
                (center style name cx (- cy (* .235 radius)) (min 18 (* .135 radius))
                  (colors-ink style) 'medium room))
              (cond
                [(and hover? (>= radius 95))
                 (canvas/translate 0 (- cy (* .043 radius) 16)
                   (lambda () (cursor-badge style caption cx w)))]
                [hover? (cursor-badge style caption cx w)]
                [(>= radius 95)
                 (center style caption cx (- cy (* .043 radius)) (min 15 (* .109 radius))
                   (colors-muted style) 'normal room)])))))))
  (define gauge
    (case-lambda
      [(key name value goal) (goal-view key name value goal night)]
      [(key name value goal style) (goal-view key name value goal style)]))

  ;; Prepared plots keep interpolation, sorting and validation out of input
  ;; and paint. The original observation table drives all readouts.
  (define-record-type channel (fields name color samples runs))
  (define-record-type ticks (fields low high intervals formatter))
  (define-record-type graph (fields channels xs horizontal vertical markers style lines tables))
  (define (dataset name color samples interpolation)
    (unless (and (text? name) (color? color) (pair? samples))
      (error 'dataset "expected a name, RGB color and nonempty XY list"))
    (let ([runs (xy-segments samples interpolation)])
      (make-channel (string->immutable-string name) color
        (map (lambda (p) (cons (car p) (cadr p))) samples) runs)))
  (define (axis low high intervals formatter)
    (unless (and (real? low) (finite? low) (real? high) (finite? high) (< low high)
                 (fixnum? intervals) (<= 1 intervals 64) (procedure? formatter))
      (error 'axis "expected finite increasing limits, 1 to 64 intervals and a formatter"))
    (make-ticks (exact low) (exact high) intervals formatter))
  (define (tick-label axis value)
    (let ([s ((ticks-formatter axis) value)])
      (unless (text? s) (error 'axis "formatter must return a nonempty string"))
      s))
  (define (unit axis value)
    (let ([lo (ticks-low axis)] [hi (ticks-high axis)])
      (unless (<= lo value hi) (error 'plot "sample outside axis" value lo hi))
      (inexact (/ (- (exact value) lo) (- hi lo)))))
  (define (coordinate axis ratio)
    (+ (ticks-low axis) (* ratio (- (ticks-high axis) (ticks-low axis)))))
  (define (plot datasets horizontal vertical markers style)
    (unless (and (pair? datasets) (list? datasets) (for-all channel? datasets)
                 (ticks? horizontal) (ticks? vertical)
                 (memq markers '(auto all none)) (colors? style))
      (error 'plot "expected datasets, two axes, auto/all/none markers and a palette"))
    (let* ([keys (list-sort < (apply append (map (lambda (d) (map car (channel-samples d))) datasets)))]
           [xs (list->vector
                 (let loop ([xs keys] [out '()])
                   (cond [(null? xs) (reverse out)]
                         [(and (pair? out) (= (car xs) (car out))) (loop (cdr xs) out)]
                         [else (loop (cdr xs) (cons (car xs) out))])))]
           [lines (map (lambda (d)
                         (map (lambda (run)
                                (map (lambda (p) (cons (unit horizontal (car p)) (unit vertical (cadr p)))) run))
                              (channel-runs d))) datasets)])
      (for-each (lambda (d)
        (when (> (length (filter (lambda (other) (equal? (channel-name d) (channel-name other))) datasets)) 1)
          (error 'plot "duplicate dataset name" (channel-name d)))) datasets)
      (make-graph datasets xs horizontal vertical markers style lines
        (map (lambda (d)
          (let ([ys (make-vector (vector-length xs) #f)])
            (for-each (lambda (p)
              (unit horizontal (car p))
              (vector-set! ys (nearest-index xs (car p)) (cdr p))) (channel-samples d))
            ys)) datasets))))
  (define (reading chart index)
    (let loop ([ds (graph-channels chart)] [tables (graph-tables chart)] [s ""])
      (if (null? ds) s
          (let* ([amount (vector-ref (car tables) index)]
                 [value (if amount (formatted (graph-style chart) amount) "—")])
            (loop (cdr ds) (cdr tables)
              (string-append s (if (string=? s "") "" "   ·   ") (channel-name (car ds)) "  " value))))))
  (define (readout chart x)
    (unless (graph? chart) (error 'readout "expected a prepared plot"))
    (let* ([xs (graph-xs chart)] [i (nearest-index xs x)])
      (cons (vector-ref xs i)
        (map (lambda (d ys) (list (channel-name d) (vector-ref ys i)))
             (graph-channels chart) (graph-tables chart)))))
  (define (caption-size node)
    (theme/type-size (view/node-theme node) 'caption))
  (define (left-edge size) (* 3.2 size))
  (define (right-edge size w) (- w size))
  (define (at-x chart node x)
    (let* ([size (caption-size node)] [w (layout/width (view/node-bounds node))]
           [lo (left-edge size)] [span (- (right-edge size w) lo)]
           [p (if (positive? span) (clamp (/ (- x lo) span) 0 1) 0)]
           [relative (if (eq? (view/node-direction node) 'rtl) (- 1 p) p)])
      (nearest-index (graph-xs chart) (coordinate (graph-horizontal chart) (exact relative)))))
  ;; A pointer belongs to one node. Only explicitly linked peers consult it.
  ;; Share the same X limits and tick sizes between peers, in either direction.
  (define (cursor-index chart tree node peers)
    (define (position n)
      (let ([p (view/local-pointer tree n)])
        (and p (at-x chart n (car p)))))
    (or (position node)
        (and (pair? peers)
             (exists (lambda (n) (and (member (view/node-key n) peers) (position n)))
                     (view/nodes tree)))))
  (define (each-tick axis available spacing draw)
    (let* ([n (ticks-intervals axis)]
           [stride (let loop ([k 1])
                     (if (and (zero? (mod n k)) (or (= n k) (>= (* available k) (* spacing n))))
                         k (loop (+ k 1))))])
      (do ([i 0 (+ i stride)]) ((> i n))
        (draw (/ i n) (tick-label axis (coordinate axis (/ i n))) (/ (* available stride) n)))))
  (define (paint-plot chart tree node w h i)
    (define size (caption-size node))
    (define style (graph-style chart))
    (define ink (colors-ink style))
    (define tint (colors-accent style))
    (define bg (colors-surface style))
    (define muted (colors-muted style))
    (define left (left-edge size))
    (define right (right-edge size w))
    (define span (- right left))
    (define xs (graph-xs chart))
    (define axis-x (graph-horizontal chart))
    (define axis-y (graph-vertical chart))
    (define short? (< h (* 12 size)))
    (define rtl? (eq? (view/node-direction node) 'rtl))
    (define (px t) (+ left (* span (if rtl? (- 1 t) t))))
    (define cursor (px (unit axis-x (vector-ref xs i))))
    (define stamp (tick-label axis-x (vector-ref xs i)))
    (define time-width (min (- w 8) (+ 22 (layout/width
                         (canvas/measure-text size stamp (colors-font style) 'semibold)))))
    (define split? (or (>= h (* 14 size)) (< (- w time-width) (* 13 size))))
    (define top (* (+ (if short? 3.2 4.1) (if split? 2 0)) size))
    (define bottom (- h (* 2 size)))
    (define height (- bottom top))
    (define (py t) (- bottom (* t height)))
    (define (draw-line d runs table)
      (define paint (channel-color d))
      (define (xy p) (list (px (car p)) (py (cdr p))))
      (define raw (channel-samples d))
      (define spacing (/ span (max 1 (- (length raw) 1))))
      (define radius (if (< spacing 12) 2.8 3.8))
      (define marks (graph-markers chart))
      (define y (vector-ref table i))
      (for-each (lambda (run)
        (let ([points (map xy run)])
          (if (null? (cdr points))
              (dot (caar points) (cadar points) 3 paint)
              (begin
                ;; Bound the contour cost. Preserve gaps and never shade
                ;; over another dataset or across a stepped vertical edge.
                (when (and (null? (cdr (graph-channels chart))) (<= (length points) 200)
                           (for-all (lambda (a b) (not (= (car a) (car b))))
                             (cdr points) (reverse (cdr (reverse points)))))
                  (canvas/fill-path
                    (cons (list (caar points) (+ bottom 1))
                      (append points (list (list (caar (last-pair points)) (+ bottom 1)))))
                    (fade paint bg)))
                (path points 2.6 paint))))) runs)
      (when (or (eq? marks 'all)
                (and (eq? marks 'auto) (>= spacing 7.5)))
        (let loop ([ps raw] [last #f])
          (unless (null? ps)
            (let* ([p (car ps)] [x (px (unit axis-x (car p)))]
                   [draw? (and (cdr p) (or (eq? marks 'all) (not last) (>= (abs (- x last)) 7.5)))])
              (when draw?
                (let ([y (py (unit axis-y (cdr p)))])
                  (dot x y radius paint) (dot x y (- radius 1.65) bg)))
              (loop (cdr ps) (if draw? x last))))))
      (when y
        (let ([cy (py (unit axis-y y))])
          (canvas/with ([opacity .23]) (dot cursor cy 12 paint))
          (dot cursor cy 7 bg) (dot cursor cy 5 paint))))
    (canvas/with ([clip (view/node-bounds node)])
      (when (eq? (view/interaction tree node) 'focus)
        (tile 0 0 w h 12 tint) (tile 2 2 (- w 4) (- h 4) 10 bg))
      (let* ([available (- w (if split? 10 (+ time-width 20)))]
             [stamp-left (if split? (clamp (- cursor (* .5 time-width)) 4 (- w time-width 4)) (- w time-width 6))]
             [ty (* (if split? 3.15 1.25) size)])
        (if (and split? (null? (cdr (graph-channels chart))))
            (let* ([d (car (graph-channels chart))] [y (vector-ref (car (graph-tables chart)) i)]
                   [value (if y (formatted style y) "—")]
                   [sz (min (* 1.52 size) (/ w 15))]
                   [room (* .47 w)] [font (colors-font style)])
              (define (side label size color right?)
                (let* ([line (canvas/fit-text label size font room 'semibold)]
                       [box (canvas/measure-text size line font 'semibold)])
                  (unless (string=? line "")
                    (canvas/label (if right? (- w 9 (layout/width box)) 9)
                       (- (* 1.25 (caption-size node)) (* .5 (layout/height box)))
                       size color line font 'semibold))))
              (side (channel-name d) (min sz (* 1.3 size)) ink #f)
              (side value sz (channel-color d) #t))
            (center style (reading chart i) (+ 6 (* .5 available)) (* 1.25 size)
              (if short? (+ size 2) (+ size 4)) ink 'semibold available))
        (tile stamp-left (- ty size) time-width (* 2 size) (* .8 size) tint)
        (center style stamp (+ stamp-left (* .5 time-width)) ty size bg 'semibold (- time-width 8)))
      (when (and (> span 30) (> height (* size 1.6)))
        (each-tick axis-y height (* 1.75 size)
          (lambda (pos text space)
            (canvas/with ([opacity .19]) (tile left (py pos) span 1 0 muted))
            (center style text (* .45 left) (py pos) size muted 'normal (- left 6))))
        (each-tick axis-x span (* size 4.5)
          (lambda (pos text space)
            (let* ([limit (min (- space 4) (* size 9))]
                   [len (min limit (layout/width (canvas/measure-text size text (colors-font style))))]
                   [x (clamp (px pos) (+ 3 (* .5 len)) (- w 3 (* .5 len)))])
              (center style text x (- h size) size muted 'normal limit))))
        (canvas/with ([opacity .58]) (canvas/line cursor (- top 7) cursor bottom 1.25 tint))
        (for-each draw-line (graph-channels chart) (graph-lines chart) (graph-tables chart)))))

  (define timeline
    (case-lambda
      [(key name chart selected change) (timeline key name chart selected change '())]
      [(key name chart selected change peers)
       (unless (and (graph? chart) (text? name) (procedure? change) (list? peers))
         (error 'timeline "expected name, plot, selected X, callback and optional list of peer keys"))
       (let* ([xs (graph-xs chart)] [n (vector-length xs)] [index (nearest-index xs selected)]
              [description (string-append (tick-label (graph-horizontal chart) (vector-ref xs index))
                             ", " (reading chart index))]
              [send (lambda (i) (change (vector-ref xs i)))]
              [el (if (= n 1)
                      (view/label key (string-append name ", " description))
                      (view/slider-mapping (lambda (node x) (at-x chart node x))
                        (view/accessible-description description
                          (view/slider key name index 0 (- n 1) 1 send))))])
         (view/paint-local (tree node w h)
           (view/size #f 220 (view/track-pointer el))
           (when (and (>= w 90) (>= h 64))
             (paint-plot chart tree node w h (or (cursor-index chart tree node peers) index)))))]))
)
