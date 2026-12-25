(library (moi-charts)
  (export bars line sparkline series area
          trend columns layer stacked-bars gauge palette inspection
          dataset axis plot readout timeline
          viewport right-axis with-guides annotation reference-line
          highlight pinchable chart title labels
          chart-theme legend selection tooltip animate
          x-axis y-axis unit time-scale zoom
          color curve axis-side orientation slice-colors
          line-series bar-series scatter-series bubble-series radar
          pie doughnut polar-area)
  (import (chezscheme) (except (moi-charts scale) zoom) (prefix (moi theme) theme/)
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

  ;; The union and observation tables stay intact when the viewport moves.
  ;; The geometry cache holds one reduced shape per prepared viewport.
  (define-record-type channel (fields name color samples trace mode axis formatter))
  (define-record-type ticks (fields low high intervals formatter))
  (define-record-type guide (fields kind start end label color))
  (define-record-type graph
    (fields channels xs horizontal vertical markers style tables domain secondary
            guides first last (mutable cache)))
  (define (dataset name color samples interpolation)
    (unless (and (text? name) (color? color) (memq interpolation '(linear stepped monotone)))
      (error 'dataset "expected a name, RGB color, XY list and interpolation"))
    (let ([trace (prepare-trace samples)])
      (make-channel (string->immutable-string name) color
        (map (lambda (p) (cons (car p) (cadr p))) samples) trace interpolation #f #f)))
  (define (right-axis dataset axis formatter)
    (unless (and (channel? dataset) (ticks? axis) (procedure? formatter))
      (error 'right-axis "expected a dataset, independent axis and value formatter"))
    (make-channel (channel-name dataset) (channel-color dataset) (channel-samples dataset)
      (channel-trace dataset) (channel-mode dataset) axis formatter))
  (define (note kind start end label color)
    (unless (and (real? start) (finite? start) (text? label) (color? color))
      (error kind "expected a finite position, label and RGB color"))
    (make-guide kind start end (string->immutable-string label) color))
  (define (annotation x label color) (note 'annotation x #f label color))
  (define (reference-line y label color) (note 'reference-line y #f label color))
  (define (highlight low high label color)
    (unless (and (real? low) (real? high) (finite? high) (< low high))
      (error 'highlight "expected increasing X limits"))
    (note 'highlight low high label color))
  (define (axis low high intervals formatter)
    (unless (and (real? low) (finite? low) (real? high) (finite? high) (< low high)
                 (fixnum? intervals) (<= 1 intervals 64) (procedure? formatter))
      (error 'axis "expected finite increasing limits, 1 to 64 intervals and a formatter"))
    (make-ticks (exact low) (exact high) intervals formatter))
  (define (tick-label axis value)
    (let ([s ((ticks-formatter axis) value)])
      (unless (text? s) (error 'axis "formatter must return a nonempty string"))
      s))
  (define (axis-ratio axis value)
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
    (let* ([keys (apply append (map (lambda (d) (map car (channel-samples d))) datasets))]
           [xs (if (null? (cdr datasets)) (list->vector keys)
                 (list->vector
                   (let loop ([xs (list-sort < keys)] [out '()])
                     (cond [(null? xs) (reverse out)]
                           [(and (pair? out) (= (car xs) (car out))) (loop (cdr xs) out)]
                           [else (loop (cdr xs) (cons (car xs) out))]))))]
           [secondary (exists channel-axis datasets)])
      (for-each (lambda (d)
        (when (> (length (filter (lambda (other) (equal? (channel-name d) (channel-name other))) datasets)) 1)
          (error 'plot "duplicate dataset name" (channel-name d)))
        (when (and (channel-axis d) (not (eq? secondary (channel-axis d))))
          (error 'plot "reuse a single right axis across datasets"))
        (for-each (lambda (p)
          (unless (and (<= (ticks-low horizontal) (car p) (ticks-high horizontal))
                       (or (not (cdr p))
                           (let ([axis (or (channel-axis d) vertical)])
                             (<= (ticks-low axis) (cdr p) (ticks-high axis)))))
            (error 'plot "sample outside axis" p))) (channel-samples d))) datasets)
      (make-graph datasets xs horizontal vertical markers style
        (map (lambda (d)
          (if (null? (cdr datasets))
              (list->vector (map cdr (channel-samples d)))
              (let ([ys (make-vector (vector-length xs) #f)])
                (for-each (lambda (p) (vector-set! ys (nearest-index xs (car p)) (cdr p)))
                          (channel-samples d)) ys))) datasets)
        horizontal secondary '() 0 (- (vector-length xs) 1) #f)))

  (define (viewport chart low high)
    (unless (and (graph? chart) (real? low) (real? high)
                 (<= (ticks-low (graph-domain chart)) low) (< low high)
                 (<= high (ticks-high (graph-domain chart))))
      (error 'viewport "expected increasing limits inside the original X axis"))
    (let* ([domain (graph-domain chart)] [xs (graph-xs chart)]
           [a (nearest-index xs low)] [b (nearest-index xs high)]
           [first (if (< (vector-ref xs a) low) (+ a 1) a)]
           [last (if (> (vector-ref xs b) high) (- b 1) b)])
      (make-graph (graph-channels chart) xs
        (axis low high (ticks-intervals domain) (ticks-formatter domain))
        (graph-vertical chart) (graph-markers chart) (graph-style chart) (graph-tables chart)
        domain (graph-secondary chart) (graph-guides chart) first last #f)))

  (define (with-guides chart guides)
    (unless (and (graph? chart) (list? guides) (for-all guide? guides))
      (error 'with-guides "expected a plot and list of annotations, lines or highlights"))
    (make-graph (graph-channels chart) (graph-xs chart) (graph-horizontal chart)
      (graph-vertical chart) (graph-markers chart) (graph-style chart) (graph-tables chart)
      (graph-domain chart) (graph-secondary chart) (list-copy guides)
      (graph-first chart) (graph-last chart) (graph-cache chart)))

  ;; Interpolate before trimming. Keep one point just outside each edge so a
  ;; crossing segment reaches the edge, including a stepped vertical jump.
  (define (trim-run run low high)
    (define (cross a b x)
      (list x (+ (cadr a) (* (- (cadr b) (cadr a)) (/ (- x (car a)) (- (car b) (car a)))))))
    (let loop ([rest run] [previous #f] [out '()])
      (cond [(null? rest) (reverse out)]
            [else
             (let* ([p (car rest)] [x (car p)]
                    [out (if (and previous (< (car previous) low) (< low x))
                             (cons (cross previous p low) out) out)])
               (cond [(> x high)
                      (reverse (if (and previous (< (car previous) high))
                                   (cons (cross previous p high) out) out))]
                     [else (loop (cdr rest) p (if (>= x low) (cons p out) out))]))])))

  (define (geometry chart width)
    (let* ([budget (min 16384 (max 1 (exact (ceiling (/ width 3)))))]
           [x (graph-horizontal chart)] [low (ticks-low x)] [high (ticks-high x)]
           [all? (eq? (graph-markers chart) 'all)]
           [cache (graph-cache chart)])
      (define (prepare d)
        (let* ([y (or (channel-axis d) (graph-vertical chart))]
               [points (trace-window (channel-trace d) low high budget)]
               [runs (xy-segments points (channel-mode d))]
               [visible (filter (lambda (p) (<= low (car p) high))
                          (if all? (map (lambda (p) (list (car p) (cdr p))) (channel-samples d)) points))])
          (cons (map (lambda (p) (cons (car p) (cadr p))) visible)
            (filter pair?
              (map (lambda (run)
                     (map (lambda (p) (cons (axis-ratio x (car p)) (axis-ratio y (cadr p))))
                          (trim-run run low high))) runs)))))
      (if (and cache (= (car cache) budget)) (cdr cache)
          (let ([shapes (map prepare (graph-channels chart))])
            (graph-cache-set! chart (cons budget shapes))
            shapes))))
  (define (channel-value chart d v)
    (if (channel-formatter d)
        (let ([s ((channel-formatter d) v)])
          (unless (text? s) (error 'right-axis "expected nonempty formatted value")) s)
        (formatted (graph-style chart) v)))
  (define (reading chart index)
    (let loop ([ds (graph-channels chart)] [tables (graph-tables chart)] [s ""])
      (if (null? ds) s
          (let* ([amount (vector-ref (car tables) index)]
                 [value (if amount (channel-value chart (car ds) amount) "—")])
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
  (define (right-edge chart size w) (- w (if (graph-secondary chart) (* 3.2 size) size)))
  (define (data-position chart w size direction x)
    (let* ([lo (left-edge size)] [span (- (right-edge chart size w) lo)]
           [p (if (positive? span) (clamp (/ (- x lo) span) 0 1) 0)])
      (if (eq? direction 'rtl) (- 1 p) p)))
  (define (at-x chart node x)
    (let ([p (data-position chart (layout/width (view/node-bounds node))
               (caption-size node) (view/node-direction node) x)])
      (clamp (nearest-index (graph-xs chart) (coordinate (graph-horizontal chart) (exact p)))
             (graph-first chart) (graph-last chart))))
  ;; Convert both local centers using the same plot gutters as inspection.
  ;; The caller decides how tightly to zoom and whether to link other plots.
  (define (pinchable chart width theme direction change element)
    (unless (and (graph? chart) (real? width) (finite? width) (positive? width)
                 (theme/theme? theme) (memq direction '(ltr rtl))
                 (procedure? change) (logbit? 3 (procedure-arity-mask change)))
      (error 'pinchable "expected plot, positive width, theme, ltr or rtl and a three-argument handler"))
    (let ([size (theme/type-size theme 'caption)])
      (view/on-pinch
        (lambda (k old-x old-y x y)
          (change k (data-position chart width size direction old-x)
                    (data-position chart width size direction x)))
        element)))
  ;; A pointer belongs to one node. Only explicitly linked peers consult it.
  ;; Share the same X limits and tick sizes between peers, in either direction.
  (define (cursor-index chart tree node peers)
    (define (position n)
      (let ([p (view/local-pointer tree n)])
        (and p (<= (graph-first chart) (graph-last chart)) (at-x chart n (car p)))))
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
    (define right (right-edge chart size w))
    (define span (- right left))
    (define xs (graph-xs chart))
    (define axis-x (graph-horizontal chart))
    (define axis-y (graph-vertical chart))
    (define short? (< h (* 12 size)))
    (define rtl? (eq? (view/node-direction node) 'rtl))
    (define (px t) (+ left (* span (if rtl? (- 1 t) t))))
    (define visible? (<= (graph-first chart) i (graph-last chart)))
    (define cursor (if visible? (px (axis-ratio axis-x (vector-ref xs i))) (* .5 w)))
    (define stamp (tick-label axis-x (vector-ref xs i)))
    (define time-width (min (- w 8) (+ 22 (layout/width
                         (canvas/measure-text size stamp (colors-font style) 'semibold)))))
    (define split? (or (>= h (* 14 size)) (< (- w time-width) (* 13 size))))
    ;; Keep guide text above the data. A peak or moving cursor must never
    ;; paint through a threshold caption. Omit colliding labels on small plots.
    (define captions? (and (not short?) (exists (lambda (g)
      (not (eq? (guide-kind g) 'highlight))) (graph-guides chart))))
    (define labels '())
    (define top (* (+ (if short? 3.2 4.1) (if split? 2 0) (if captions? 1.15 0)) size))
    (define bottom (- h (* 2 size)))
    (define height (- bottom top))
    (define (py t) (- bottom (* t height)))
    (define (draw-guide g)
      (define x (guide-start g))
      (define paint (guide-color g))
      (define label (guide-label g))
      (define low (ticks-low axis-x))
      (define high (ticks-high axis-x))
      (define (badge u)
        (when captions?
          (let* ([limit (min span (+ 14 (layout/width
                             (canvas/measure-text size label (colors-font style) 'medium))))]
                 [half (* .5 limit)] [cx (clamp u (+ left half) (- right half))]
                 [a (- cx half)] [b (+ cx half)])
            (unless (exists (lambda (r) (and (< a (cdr r)) (< (car r) b))) labels)
              (set! labels (cons (cons a b) labels))
              (center style label cx (- top (* size 1.32)) size paint 'medium (- limit 6))))))
      (case (guide-kind g)
        [(highlight)
         (let ([a (max low x)] [b (min high (guide-end g))])
           (when (< a b)
             (let ([u (px (axis-ratio axis-x a))] [v (px (axis-ratio axis-x b))])
               (canvas/with ([opacity .13]) (tile (min u v) top (abs (- v u)) height 0 paint))
               (canvas/with ([opacity .6])
                 (canvas/line u top u bottom 1 paint)
                 (canvas/line v top v bottom 1 paint)))))]
        [(annotation)
         (when (<= low x high)
           (let ([u (px (axis-ratio axis-x x))])
             (canvas/with ([opacity .65]) (canvas/line u top u bottom 1 paint))
             (badge u)))]
        [(reference-line)
         (when (<= (ticks-low axis-y) x (ticks-high axis-y))
           (let ([v (py (axis-ratio axis-y x))])
             (canvas/with ([opacity .55]) (canvas/line left v right v 1 paint))
             (badge (if rtl? left right))))]))
    (define (draw-line d shape table)
      (define runs (cdr shape))
      (define vertical (or (channel-axis d) axis-y))
      (define paint (channel-color d))
      (define (xy p) (list (px (car p)) (py (cdr p))))
      (define raw (car shape))
      (define spacing (/ span (max 1 (- (length raw) 1))))
      (define radius (if (< spacing 12) 2.8 3.8))
      (define marks (graph-markers chart))
      (define y (and visible? (vector-ref table i)))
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
            (let* ([p (car ps)] [x (px (axis-ratio axis-x (car p)))]
                   [draw? (and (cdr p) (or (eq? marks 'all) (not last) (>= (abs (- x last)) 7.5)))])
              (when draw?
                (let ([y (py (axis-ratio vertical (cdr p)))])
                  (dot x y radius paint) (dot x y (- radius 1.65) bg)))
              (loop (cdr ps) (if draw? x last))))))
      (when y
        (let ([cy (py (axis-ratio vertical y))])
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
                   [value (if y (channel-value chart d y) "—")]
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
        ;; End labels move inward near the edge. Reserve that displacement
        ;; before choosing a stride, including for mm:ss and RTL displays.
        (let* ([edge (max 0 (- (min left (- w right)) 4))]
               [measure (lambda (s)
                          (layout/width (canvas/measure-text size s (colors-font style))))]
               [wide (min (* 9 size) (max (measure (tick-label axis-x (ticks-low axis-x)))
                                          (measure (tick-label axis-x (ticks-high axis-x)))))]
               [spacing (+ 9 wide (max 0 (- (* .5 wide) edge)))])
          (each-tick axis-x span (max (* size 4.5) spacing)
            (lambda (pos text space)
              (let* ([limit (min (* 9 size) (- space 8) (* 2/3 (+ edge space -8)))]
                     [len (min limit (measure text))]
                     [x (clamp (px pos) (+ 3 (* .5 len)) (- w 3 (* .5 len)))])
                (center style text x (- h size) size muted 'normal limit)))))
        (when (graph-secondary chart)
          (each-tick (graph-secondary chart) height (* 1.75 size)
            (lambda (pos text space)
              (center style text (* .5 (+ right w)) (py pos) size muted 'normal (- w right 6)))))
        (for-each draw-guide (graph-guides chart))
        (when visible?
          (canvas/with ([opacity .58]) (canvas/line cursor (- top 7) cursor bottom 1.25 tint)))
        (for-each draw-line (graph-channels chart) (geometry chart span) (graph-tables chart)))))

  (define timeline
    (case-lambda
      [(key name chart selected change) (timeline key name chart selected change '())]
      [(key name chart selected change peers)
       (unless (and (graph? chart) (text? name) (procedure? change) (list? peers))
         (error 'timeline "expected name, plot, selected X, callback and optional list of peer keys"))
       (let* ([xs (graph-xs chart)] [lo (graph-first chart)] [hi (graph-last chart)]
              [index (nearest-index xs selected)]
              [description (string-append (tick-label (graph-horizontal chart) (vector-ref xs index))
                             ", " (reading chart index)
                             (if (<= lo index hi) "" ", outside visible interval")
                             (apply string-append
                               (map (lambda (g) (string-append ", " (guide-label g)))
                                    (graph-guides chart))))]
              [send (lambda (i) (change (vector-ref xs i)))]
              [el (cond
                    [(or (> lo hi) (= (vector-length xs) 1))
                     (view/label key (string-append name ", " description))]
                    [(= lo hi)
                     (view/button key (string-append name ", " (reading chart lo)) (send lo))]
                    [else
                     (view/slider-mapping (lambda (node x) (at-x chart node x))
                       (view/accessible-description description
                         (view/slider key name (clamp index lo hi) lo hi 1 send)))])])
         (view/paint-local (tree node w h)
           (view/size #f 220 (view/track-pointer el))
           (when (and (>= w 90) (>= h 64))
             (paint-plot chart tree node w h (or (cursor-index chart tree node peers) index)))))]))

  ;; Composition. Options are typed values, never application messages.
  (define-record-type clause (fields tag value))
  (define-record-type layer-spec
    (fields kind name data color side mode segments))
  (define (finite-number? v) (and (real? v) (finite? (inexact v))))
  (define (one-of who value choices)
    (unless (memq value choices) (error who "expected one of" choices value))
    (make-clause who value))
  (define (options-of who allowed parts)
    (fold-left
      (lambda (options part)
        (unless (and (clause? part) (memq (clause-tag part) allowed))
          (error who "unexpected option, expected one of" allowed part))
        (let ([tag (clause-tag part)])
          (when (assq tag options) (error who "duplicate option" tag))
          (cons (cons tag (clause-value part)) options)))
      '() parts))
  (define (setting options key default)
    (let ([entry (assq key options)]) (if entry (cdr entry) default)))
  (define (caption who text)
    (unless (text? text) (error who "expected a nonempty string"))
    (make-clause who (string->immutable-string text)))
  (define (title text) (caption 'title text))
  (define (unit text) (caption 'unit text))
  (define (color rgb)
    (unless (color? rgb) (error 'color "expected a 24-bit RGB color"))
    (make-clause 'color rgb))
  (define (curve mode) (one-of 'curve mode '(linear stepped monotone)))
  (define (axis-side side) (one-of 'axis-side side '(left right)))
  (define (orientation direction) (one-of 'orientation direction '(horizontal vertical)))
  (define (tooltip mode) (one-of 'tooltip mode '(nearest shared none)))
  (define (animate mode) (one-of 'animate mode '(spring tween none)))
  (define (time-scale interval) (one-of 'time-scale interval '(second minute hour)))
  (define (chart-theme style)
    (unless (colors? style) (error 'chart-theme "expected a palette"))
    (make-clause 'chart-theme style))
  (define (labels names)
    (unless (and (list? names) (for-all text? names)) (error 'labels "expected category names"))
    (make-clause 'labels (list->vector (map string->immutable-string names))))
  (define (slice-colors paints)
    (unless (and (list? paints) (pair? paints) (for-all color? paints))
      (error 'slice-colors "expected RGB colors"))
    (make-clause 'slice-colors (list->vector paints)))
  (define (x-axis scale)
    (unless (or (ticks? scale) (and (clause? scale) (eq? (clause-tag scale) 'time-scale)))
      (error 'x-axis "expected axis or time-scale"))
    (make-clause 'x-axis scale))
  (define (y-axis side . options)
    (unless (memq side '(left right)) (error 'y-axis "expected left or right"))
    (let ([scales (filter ticks? options)])
      (when (> (length scales) 1) (error 'y-axis "expected at most one axis"))
      (make-clause side (cons (and (pair? scales) (car scales))
        (setting (options-of 'y-axis '(unit) (remp ticks? options)) 'unit "")))))
  (define (callback? f n)
    (and (procedure? f) (logbit? n (procedure-arity-mask f))))
  (define (selection name index change)
    (unless (and (text? name) (fixnum? index) (>= index 0) (callback? change 2))
      (error 'selection "expected series name, zero-based index and (name index) callback"))
    (make-clause 'selection (list name index change)))
  (define legend
    (case-lambda
      [(position) (legend position '() #f)]
      [(position hidden toggle)
       (unless (and (memq position '(top bottom none)) (list? hidden) (for-all text? hidden)
                    (or (not toggle) (callback? toggle 1)))
         (error 'legend "expected top, bottom or none, hidden names and a toggle callback"))
       (make-clause 'legend (list position hidden toggle))]))
  (define zoom
    (case-lambda
      [(direction) (zoom direction #f)]
      [(direction change)
       (unless (and (eq? direction 'horizontal) (or (not change) (callback? change 3)))
         (error 'zoom "expected horizontal and an optional (factor old-x new-x) callback"))
       (make-clause 'zoom (or change 'event))]))
  ;; Preserve declaration order, even for coincident scatter points.
  (define (make-series kind name samples options)
    (define opts (options-of kind
      (case kind [(line) '(color curve axis-side)] [(radar) '(color)]
        [(pie doughnut polar) '()] [else '(color axis-side)]) options))
    (define mode (setting opts 'curve 'linear))
    (define (point sample i)
      (cond
        [(and (finite-number? sample) (memq kind '(bar line radar polar pie doughnut))
              (or (memq kind '(bar line)) (>= sample 0)))
         (list i sample)]
        [(and (memq kind '(line scatter bubble bar)) (list? sample)
              (= (length sample) (if (eq? kind 'bubble) 3 2))
              (for-all finite-number? sample)
              (or (not (eq? kind 'bubble)) (positive? (caddr sample))))
         (map values sample)]
        [else (error kind "invalid sample for series" name i sample)]))
    (unless (and (text? name) (list? samples)) (error kind "expected a name and a list of samples"))
    (let ([ps (map point samples (iota (length samples)))])
      (when (and (eq? kind 'radar) (not (<= 3 (length ps) 64)))
        (error kind "radar requires 3 to 64 spokes"))
      (make-layer-spec kind (string->immutable-string name) (list->vector ps)
        (setting opts 'color #f) (setting opts 'axis-side 'left) mode
        (and (eq? kind 'line)
             ;; Interpolate display geometry in floating point. Keep raw
             ;; coordinates and large timestamp differences exact.
             (xy-segments
               (if (eq? mode 'monotone)
                   (map (lambda (p) (list (car p) (inexact (cadr p)))) ps)
                   ps) mode)))))
  (define (line-series name samples . options) (make-series 'line name samples options))
  (define (bar-series name samples . options) (make-series 'bar name samples options))
  (define (scatter-series name samples . options) (make-series 'scatter name samples options))
  (define (bubble-series name samples . options) (make-series 'bubble name samples options))
  (define (radar name samples . options) (make-series 'radar name samples options))
  (define (pie name samples) (make-series 'pie name samples '()))
  (define (doughnut name samples) (make-series 'doughnut name samples '()))
  (define (polar-area name samples) (make-series 'polar name samples '()))

  ;; A observation always refers to the source sample. A legend entry controls
  ;; one whole series, or one sector when a single series is partitioned.
  (define-record-type observation (fields series index group point))
  (define (data-name d) (layer-spec-name (observation-series d)))
  (define (data-x d) (car (observation-point d)))
  (define (data-y d) (cadr (observation-point d)))
  (define (sector? kind) (memq kind '(pie doughnut polar)))
  (define swatches '#(#x86abff #xff847e #x68dccc #xffc56d #xc0a1ff #x66bbef))
  (define (pick-color v i) (vector-ref v (mod i (vector-length v))))
  (define (different? strings)
    (let ([seen (make-hashtable string-hash string=?)])
      (for-all (lambda (s)
                 (and (not (hashtable-contains? seen s))
                      (begin (hashtable-set! seen s #t) #t))) strings)))
  (define (tick-text value)
    (let ([rounded (/ (exact (round (* value 100))) 100)])
      (if (integer? rounded) (number->string rounded) (number->string (inexact rounded)))))
  (define (x-caption scale x)
    (cond [(ticks? scale) (tick-label scale x)]
          [(clause? scale)
           (let* ([seconds (exact (round (* (abs x)
                            (case (clause-value scale) [(second) 1] [(minute) 60] [else 3600]))))]
                  [hours (div seconds 3600)] [minutes (mod (div seconds 60) 60)])
             (string-append (if (< x 0) "-" "")
               (if (> hours 0) (format "~a:~2,'0d:" hours minutes) (format "~2,'0d:" minutes))
               (format "~2,'0d" (mod seconds 60))))]
          [else (tick-text x)]))
  ;; Pick four evenly spaced ticks from rounded multiples, reserving zero for bars.
  (define (data-range explicit numbers zero?)
    (cond [explicit (cons (ticks-low explicit) (ticks-high explicit))]
          [(null? numbers) '(0 . 1)]
          [else
           (let* ([seed (if zero? 0 (car numbers))]
                  [lo (fold-left min seed numbers)] [hi (fold-left max seed numbers)]
                  [span (if (= lo hi) (max 1 (abs hi)) (- (exact hi) (exact lo)))]
                  [magnitude (expt 10 (exact (floor (/ (log (max 1e-300 (min 1e300 (inexact (/ span 4))))) (log 10)))))]
                  [step (or (find (lambda (k)
                                    (<= (- (ceiling (/ hi k)) (floor (/ lo k))) 4))
                                  (map (lambda (v) (* v magnitude)) '(1 2 5/2 4 5 10 20)))
                            magnitude)]
                  [lower (* step (exact (floor (/ lo step))))]
                  [upper (* step (exact (ceiling (/ hi step))))]
                  [slack (max 0 (- (* step 4) (- upper lower)))]
                  [offset (cond [(and zero? (>= lo 0)) 0]
                                [(and zero? (<= hi 0)) slack]
                                [else (* step (floor (/ slack step 2)))])])
             (cons (- lower offset) (+ (- lower offset) (* step 4))))]))
  (define (position-in limits value)
    (/ (- value (car limits)) (- (cdr limits) (car limits))))
  (define (within? limits x) (<= (car limits) x (cdr limits)))
  (define (at-fraction limits t) (+ (car limits) (* t (- (cdr limits) (car limits)))))
  (define (distance2 x y a b) (+ (* (- x a) (- x a)) (* (- y b) (- y b))))

  (define-record-type scene
    (fields opts layers style kind names paints visible groups stops xr yl yr horizontal?))
  (define (prepare-scene parts)
    (define layers (filter layer-spec? parts))
    (define opts (options-of 'chart
      '(title chart-theme labels slice-colors orientation tooltip animate selection legend
              left right x-axis zoom) (remp layer-spec? parts)))
    (define (get k fallback) (setting opts k fallback))
    (define kind (if (null? layers) (error 'chart "expected at least one series")
                     (layer-spec-kind (car layers))))
    (define slices? (sector? kind))
    (define radial? (or slices? (eq? kind 'radar)))
    (define horizontal? (eq? (get 'orientation 'vertical) 'horizontal))
    (define style (get 'chart-theme night))
    (define categories (get 'labels #f))
    (define n (vector-length (layer-spec-data (car layers))))
    (define names
      (if slices?
          (if categories (vector->list categories)
              (map (lambda (i) (number->string (+ i 1))) (iota n)))
          (map layer-spec-name layers)))
    (define paints
      (list->vector
        (if slices?
            (map (lambda (i)
                   (cond [(get 'slice-colors #f) => (lambda (v) (pick-color v i))]
                         [(zero? i) (colors-accent style)]
                         [else (pick-color swatches (- i 1))])) (iota n))
            (map (lambda (s i) (or (layer-spec-color s)
                                 (if (zero? i) (colors-accent style) (pick-color swatches (- i 1)))))
                 layers (iota (length layers))))))
    (define hidden (cadr (get 'legend '(none () #f))))
    (define visible (list->vector (map (lambda (name) (not (member name hidden))) names)))
    (define groups
      (map (lambda (s j)
             (let ([v (layer-spec-data s)])
               (map (lambda (i) (make-observation s i (if slices? i j) (vector-ref v i)))
                    (iota (vector-length v)))))
           layers (iota (length layers))))
    (define all (apply append groups))
    (define (on-side? side s) (eq? (layer-spec-side s) side))
    (define (y-range side)
      (let* ([values (map data-y (filter (lambda (d) (on-side? side (observation-series d))) all))]
             [spec (car (get side '(#f . "")))]
             [bars? (exists (lambda (s) (and (on-side? side s) (eq? (layer-spec-kind s) 'bar))) layers)]
             [range (data-range spec values (or bars? radial?))])
        (unless (and (or (not bars?) (within? range 0))
                     (or (not radial?) (zero? (car range)))
                     (for-all (lambda (v) (within? range v)) values))
          (error 'chart "axis excludes observations or baseline" side))
        range))
    (define xr
      (let ([scale (get 'x-axis #f)])
        (cond [(ticks? scale) (data-range scale '() #f)]
              [(or categories (null? all)) (cons -.5 (- (max 1 n) .5))]
              [else
               (let* ([xs (map data-x all)] [lo (fold-left min (car xs) xs)]
                      [hi (fold-left max (car xs) xs)]
                      [gap (if (= hi lo) .5
                               (if (exists (lambda (s) (eq? 'bar (layer-spec-kind s))) layers)
                                   (/ (- hi lo) (max 2 (* 2 (- n 1)))) 0))])
                 (cons (- lo gap) (+ hi gap)))])))
    (unless (different? names) (error 'chart "duplicate series or slice name" names))
    (unless (for-all (lambda (name) (member name names)) hidden)
      (error 'legend "unknown hidden series or slice" hidden))
    (when (and (not slices?) (get 'slice-colors #f))
      (error 'chart "slice-colors requires pie, doughnut or polar area"))
    (when (and horizontal? (or (get 'zoom #f) (get 'right #f) (get 'x-axis #f)
                               (exists (lambda (s) (eq? (layer-spec-side s) 'right)) layers)))
      (error 'chart "horizontal bars use one value axis and categories"))
    (when (and radial? (or horizontal? (get 'zoom #f) (get 'right #f) (get 'x-axis #f)))
      (error 'chart "radial charts use a single value axis"))
    (when (and categories (get 'x-axis #f)) (error 'chart "choose labels or x-axis"))
    (when (and slices? (not (= 1 (length layers)))) (error 'chart "expected one sector series"))
    (for-each
      (lambda (s)
        (let ([k (layer-spec-kind s)] [v (layer-spec-data s)])
          (unless (cond [horizontal? (eq? k 'bar)] [radial? (eq? kind k)]
                        [else (memq k '(bar line scatter bubble))])
            (error 'chart "incompatible chart types" kind k))
          (when (or (and (eq? kind 'radar) (not (= n (vector-length v))))
                    (and categories (not (= (vector-length categories) (vector-length v)))))
            (error 'chart "mismatched category counts"))
          (when (and (or categories horizontal?)
                     (not (for-all (lambda (p i) (= (car p) i))
                            (vector->list v) (iota (vector-length v)))))
            (error 'chart "categories require zero-based X positions"))
          (when (and (eq? k 'bar)
                     (not (let loop ([i 1])
                            (or (>= i (vector-length v))
                                (and (< (car (vector-ref v (- i 1))) (car (vector-ref v i)))
                                     (loop (+ i 1)))))))
            (error 'chart "bar X values must increase"))))
      layers)
    (make-scene opts layers style kind names paints visible groups
      (list->vector
        (filter (lambda (d) (and (vector-ref visible (observation-group d))
                                 (within? xr (data-x d)))) all))
      xr (y-range 'left) (y-range 'right) horizontal?))
  (define (label-for sc d)
    (let ([opts (scene-opts sc)])
      (cond [(setting opts 'labels #f) => (lambda (v) (vector-ref v (observation-index d)))]
            [(or (sector? (scene-kind sc)) (eq? 'radar (scene-kind sc)))
             (number->string (+ 1 (observation-index d)))]
            [else (x-caption (setting opts 'x-axis #f) (data-x d))])))
  (define (value-for sc d)
    (let* ([axis (setting (scene-opts sc) (layer-spec-side (observation-series d)) '(#f . ""))]
           [suffix (cdr axis)])
      (string-append (if (car axis) (tick-label (car axis) (data-y d))
                         (formatted (scene-style sc) (data-y d)))
        (if (string=? suffix "") "" (string-append " " suffix))
        (if (eq? (layer-spec-kind (observation-series d)) 'bubble)
            (string-append " × " (tick-text (caddr (observation-point d)))) ""))))
  (define (describe sc d)
    (define (part other) (string-append (data-name other) " " (value-for sc other)))
    (let ([mode (setting (scene-opts sc) 'tooltip 'nearest)])
      (cond [(not d) "No visible data"]
            [(sector? (scene-kind sc)) (string-append (label-for sc d) "  " (value-for sc d))]
            [(eq? mode 'shared)
             (fold-left (lambda (s row)
                          (let ([v (if (and (pair? row) (eq? (observation-series (car row)) (observation-series d)))
                                       d
                                       (find (lambda (p) (and (= (data-x p) (data-x d))
                                                  (vector-ref (scene-visible sc) (observation-group p)))) row))])
                            (if v (string-append s "   " (part v)) s)))
                        (label-for sc d) (scene-groups sc))]
            [else (string-append (label-for sc d) "   " (part d))])))
  (define (selected-stop sc)
    (let ([selection (setting (scene-opts sc) 'selection #f)] [v (scene-stops sc)])
      (let loop ([i 0])
        (if (or (not selection) (= i (vector-length v))) 0
            (let ([d (vector-ref v i)])
              (if (and (string=? (data-name d) (car selection)) (= (observation-index d) (cadr selection)))
                  i (loop (+ i 1))))))))
  (define (series-opacity sc node i)
    (if (and (< i (vector-length channels)) (not (eq? 'none (setting (scene-opts sc) 'animate 'tween))))
        (clamp (view/animated node (vector-ref channels i)) 0 1)
        (if (vector-ref (scene-visible sc) i) 1 0)))
  (define (with-fades sc el)
    (let* ([mode (setting (scene-opts sc) 'animate 'tween)]
           [curve (if (eq? mode 'spring) (motion/spring 3 .85) flow)]
           [visible (scene-visible sc)])
      (let loop ([i 0] [el el])
        (if (or (eq? mode 'none) (= i (min (vector-length visible) (vector-length channels)))) el
            (loop (+ i 1) (view/animate (vector-ref channels i)
                           (if (vector-ref visible i) 1 0) curve el))))))

  ;; Hit testing and paint visit the very same animated marks. The extra
  ;; arguments describe a circle, a rectangle, or an annular sector.
  (define (radial-marks sc node w h draw? visit)
    (define kind (scene-kind sc))
    (define style (scene-style sc))
    (define cx (* .5 w))
    (define cy (+ 55 (* .5 (- h 55))))
    (define radar? (eq? kind 'radar))
    (define radius (max 1 (min (- (* .5 w) (if radar? 53 12))
                                (- (* .5 (- h 55)) (if radar? 21 9)))))
    (define row (car (scene-groups sc)))
    (define n (length row))
    (define turn (* 2 pi))
    (define top (* -.5 pi))
    (define dir (if (eq? (view/node-direction node) 'rtl) -1 1))
    (define (angle i) (+ top (* dir turn (/ i n))))
    (define (xy i r)
      (let ([a (angle i)]) (list (+ cx (* r (cos a))) (+ cy (* r (sin a))))))
    (define high (cdr (scene-yl sc)))
    (define grid (mix (colors-surface style) (colors-muted style) .24))
    (define (level d) (series-opacity sc node (observation-group d)))
    (define (weight d) (* (level d) (if (eq? kind 'polar) 1 (data-y d))))
    (define (spokes)
      (for-each
        (lambda (f)
          (canvas/stroke-path (map (lambda (d) (xy (observation-index d) (* f radius))) row)
                              1 grid 'round 'round #t))
        '(.25 .5 .75 1))
      (for-each
        (lambda (d)
          (let* ([i (observation-index d)] [a (angle i)] [p (xy i radius)]
                 [x (+ (car p) (* 25 (cos a)))] [y (+ (cadr p) (* 12 (sin a)))])
            (canvas/line cx cy (car p) (cadr p) 1 grid)
            (when (<= n 10)
              (center style (label-for sc d) x y 12 (colors-muted style) 'medium 56))))
        row))
    (cond
      [radar?
       (when draw? (spokes))
       (for-each
         (lambda (group)
           (let* ([alpha (level (car group))]
                  [paint (vector-ref (scene-paints sc) (observation-group (car group)))]
                  [points (map (lambda (d) (xy (observation-index d) (* radius (/ (data-y d) high)))) group)])
             (when (and draw? (> alpha 0))
               (canvas/with ([opacity alpha])
                 ;; A zero spoke can fold the contour onto its center.
                 (when (for-all (lambda (d) (> (data-y d) 0)) group)
                   (canvas/with ([opacity .17]) (canvas/fill-path points paint)))
                 (unless (for-all (lambda (d) (zero? (data-y d))) group)
                   (canvas/stroke-path points 2.4 paint 'round 'round #t))))
             (for-each (lambda (d p) (visit d 'dot (car p) (cadr p) 4 0 0 0)) group points)))
         (scene-groups sc))]
      [else
       (let* ([hole (if (eq? kind 'doughnut) (* .66 radius) 0)]
              [total (fold-left (lambda (a d) (+ a (weight d))) 0 row)]
              [amount (fold-left (lambda (a d) (+ a (* (level d) (data-y d)))) 0 row)])
         (when (and draw? (eq? kind 'polar))
           (for-each (lambda (f) (canvas/arc cx cy (* f radius) 0 turn 1 grid)) '(.25 .5 .75 1)))
         (when (and draw? (or (zero? amount) (> hole 0)))
           (center style (formatted style amount) cx (- cy 7) 23 (colors-ink style) 'bold (* radius 1.14))
           (center style "Total" cx (+ cy 14) 13 (colors-muted style) 'medium radius))
         (when (> total 0)
           (let loop ([ds row] [start top])
             (unless (null? ds)
               (let* ([d (car ds)] [span (* turn (/ (weight d) total))]
                      [end (+ start (* dir span))]
                      [gap (if (>= span (- turn .00001)) 0 (min (* span .12) (/ 1.5 radius)))]
                      [r (if (eq? kind 'polar) (* radius (/ (data-y d) high)) radius)])
                 (when (and (> r hole) (> span .000001))
                   (visit d 'sector cx cy hole r (+ (min start end) gap) (- (max start end) gap)))
                 (loop (cdr ds) end))))))]))
  (define (cartesian-marks sc node w h draw? visit)
    (define style (scene-style sc))
    (define opts (scene-opts sc))
    (define rtl? (eq? (view/node-direction node) 'rtl))
    (define across? (scene-horizontal? sc))
    (define (bar? s) (eq? 'bar (layer-spec-kind s)))
    (define rows (scene-groups sc))
    (define layers (scene-layers sc))
    (define bars (filter bar? layers))
    (define right? (exists (lambda (s) (eq? (layer-spec-side s) 'right)) layers))
    ;; Insets reserve the whole bubble plus the selected ring at both extrema.
    (define pad
      (min (* .15 (min w h))
        (fold-left (lambda (p row)
                     (if (and (pair? row) (eq? 'bubble (layer-spec-kind (observation-series (car row)))))
                         (fold-left (lambda (n d) (max n (min 32 (caddr (observation-point d))))) p row)
                         p)) 0 rows)))
    (define left (+ pad (if across? (min 82 (* w .27)) (min 48 (* w .18)))))
    (define right (- w (if right? left (+ 19 pad))))
    (define width (- right left))
    (define top (+ 65 pad))
    (define bottom (- h 30 pad))
    (define height (- bottom top))
    (define xr (scene-xr sc))
    (define labels (setting opts 'labels #f))
    (define muted (colors-muted style))
    (define grid (mix (colors-surface style) muted .18))
    (define (fx t) (+ left (* width (if rtl? (- 1 t) t))))
    (define (px x) (fx (position-in xr x)))
    (define (fy t) (- bottom (* height t)))
    (define (yr s) (if (eq? (layer-spec-side s) 'right) (scene-yr sc) (scene-yl sc)))
    (define (py s y) (fy (position-in (yr s) y)))
    (define (cy x) (+ top (* height (position-in xr x))))
    (define (x-label x)
      (if labels (vector-ref labels (exact x)) (x-caption (setting opts 'x-axis #f) x)))
    (define (scale-label side range f)
      (let ([axis (car (setting opts side '(#f . "")))] [v (at-fraction range f)])
        (if axis (tick-label axis v) (tick-text v))))
    (define (ticks)
      (let* ([yaxis (car (setting opts 'left '(#f . "")))]
             [steps (let ([count (if yaxis (ticks-intervals yaxis) 4)]
                           [room (max 1 (exact (floor (/ (if across? width height) (if across? 46 29)))))])
                       (if (<= count room) count (if (and (even? count) (>= room 2)) 2 1)))])
        (do ([i 0 (+ i 1)]) ((> i steps))
          (let ([f (/ i steps)])
            (if across?
                (begin
                  (canvas/line (fx f) top (fx f) bottom 1 grid)
                  (center style (scale-label 'left (scene-yl sc) f) (fx f) (- h 13) 12 muted 'medium 38))
                (begin
                  (canvas/line left (fy f) right (fy f) 1 grid)
                  (center style (scale-label 'left (scene-yl sc) f) (* .47 (- left pad)) (fy f)
                          12 muted 'medium (- left pad 4))
                  (when right?
                    (center style (scale-label 'right (scene-yr sc) f) (+ right pad (* .53 (- left pad))) (fy f)
                            12 muted 'medium (- left pad 4))))))))
      (cond
        [(or labels across?)
         (let* ([n (length (car rows))]
                [spacing (/ (if across? height width) (max 1 n))]
                [skip (max 1 (exact (ceiling (/ (if across? 19 34) spacing))))])
           (do ([i 0 (+ i skip)]) ((>= i n))
             (if across?
                 (center style (x-label i) (* .47 left) (cy i) 13 muted 'medium (- left 7))
                 (center style (x-label i) (px i) (- h 13) 12 muted 'medium (- (* spacing skip) 3)))))]
        [else
         (let* ([scale (setting opts 'x-axis #f)]
                [steps (min (if (ticks? scale) (ticks-intervals scale) 4)
                            (max 1 (exact (floor (/ width 76)))))])
           (do ([i 0 (+ i 1)]) ((> i steps))
             (let ([f (/ i steps)])
               (center style (x-label (at-fraction xr f)) (clamp (fx f) 33 (- w 33))
                       (- h 13) 12 muted 'medium 65))))])
      (when (and (pair? bars) (within? (yr (car bars)) 0))
        (let ([base (position-in (yr (car bars)) 0)])
          (if across? (canvas/line (fx base) top (fx base) bottom 1.35 muted)
              (canvas/line left (fy base) right (fy base) 1.35 muted)))))
    (define (draw-row s group j)
      (define kind (layer-spec-kind s))
      (define paint (vector-ref (scene-paints sc) j))
      (define opacity (series-opacity sc node j))
      (define (bar d)
        (let* ([v (layer-spec-data s)] [i (observation-index d)] [x (data-x d)]
               [gap (min (if (zero? i) +inf.0 (- x (car (vector-ref v (- i 1)))))
                         (if (= (+ i 1) (vector-length v)) +inf.0 (- (car (vector-ref v (+ i 1))) x)))]
               [space (* (if across? height width) (min .8 (/ gap (- (cdr xr) (car xr)))))]
               [count (length bars)] [slot (min 42 (/ (* .76 space) count))]
               [offset (* slot (- (- count (length (memq s bars))) (* .5 count)))] [size (* .89 slot)]
               [zero (position-in (yr s) 0)] [value (position-in (yr s) (data-y d))])
          (if across?
              (visit d 'rect (min (fx zero) (fx value)) (+ (cy x) offset)
                     (abs (- (fx zero) (fx value))) size 0 0)
              (visit d 'rect (+ (px x) offset) (min (fy zero) (fy value))
                     size (abs (- (fy zero) (fy value))) 0 0))))
      (when (positive? opacity)
        (when (and draw? (eq? kind 'line))
          (canvas/with ([opacity opacity])
            (for-each (lambda (run)
                        (path (map (lambda (p) (list (px (car p)) (py s (cadr p)))) run) 2.6 paint))
                      (layer-spec-segments s))))
        (for-each
          (lambda (d)
            (when (within? xr (data-x d))
              (if (bar? s) (bar d)
                  (visit d 'dot (px (data-x d)) (py s (data-y d))
                         (case kind [(bubble) (min pad (caddr (observation-point d)))]
                           [(scatter) 5] [else 3.5]) 0 0 0))))
          group)))
    (define (marks)
      (for-each (lambda (is-bar?)
                  (for-each (lambda (s row i) (when (eq? is-bar? (bar? s)) (draw-row s row i)))
                            layers rows (iota (length rows))))
                '(#t #f)))
    (if draw?
        (let ([box (view/node-bounds node)])
          (ticks)
          (canvas/with ([clip (bounds (+ (layout/x box) left (- pad) -10) (+ (layout/y box) top (- pad) -10)
                                      (+ width 20 pad pad) (+ height 20 pad pad))])
            (marks)))
        (marks)))

  (define (each-mark sc node w h draw? visit)
    (when (and (>= w 138) (>= h 135))
      ((if (memq (scene-kind sc) '(pie doughnut polar radar)) radial-marks cartesian-marks)
       sc node w h draw? visit)))
  (define (hit sc node w h x y)
    (define best +inf.0)
    (define found #f)
    (when (and (<= 0 x w) (<= 52 y h))
      (each-mark sc node w h #f
        (lambda (d shape a b c e start end)
          (when (vector-ref (scene-visible sc) (observation-group d))
            (let ([score
                   (case shape
                     [(sector)
                      (let ([dist (distance2 x y a b)])
                        (and (> dist 0) (<= (* c c) dist (* e e))
                             (let* ([angle (atan (- y b) (- x a))]
                                    [turn (* 2 pi)] [delta (- angle start)])
                               (and (<= (- delta (* turn (floor (/ delta turn)))) (- end start)) 0))))]
                     [(rect) (and (<= a x (+ a (max c .8))) (<= b y (+ b (max e .8))) 0)]
                     [else (let ([dist (distance2 x y a b)])
                             (and (or (eq? (layer-spec-kind (observation-series d)) 'line)
                                      (<= dist (expt (+ 11 c) 2)))
                                  (max 0 (- (sqrt dist) c))))])])
              (when (and score (<= score best)) (set! best score) (set! found d)))))))
    found)
  ;; Thick arc strokes can fold inward at a zero inner radius. Tessellate
  ;; disk slices directly, including a separate full-disk case.
  (define (paint-sector x y inner outer start end paint)
    (cond
      [(>= (- end start) (- (* 2 pi) .000001))
       (if (positive? inner)
           (canvas/arc x y (* .5 (+ outer inner)) start end (- outer inner) paint 'butt)
           (dot x y outer paint))]
      [else
       (let* ([span (- end start)]
              [count (min 253 (max 2 (exact (ceiling (* span (sqrt (* 3 outer)))))))]
              [points (map (lambda (i)
                             (let ([a (+ start (* span (/ i count)))])
                               (list (+ x (* outer (cos a))) (+ y (* outer (sin a))))))
                           (iota (+ count 1)))])
         (canvas/fill-path
           (if (positive? inner)
               (append points
                 (map (lambda (i)
                        (let ([a (- end (* span (/ i count)))])
                          (list (+ x (* inner (cos a))) (+ y (* inner (sin a))))))
                      (iota (+ count 1))))
               (cons (list x y) points)) paint))]))
  (define (draw-scene sc tree node w h selected)
    (define style (scene-style sc))
    (define ink (colors-ink style))
    (define surface (colors-surface style))
    (define pointer (view/local-pointer tree node))
    (define active (or (and pointer (hit sc node w h (car pointer) (cadr pointer))) selected))
    (define opts (scene-opts sc))
    (define name (setting opts 'title (layer-spec-name (car (scene-layers sc)))))
    (define (mark d shape x y r size start end)
      (define paint (vector-ref (scene-paints sc) (observation-group d)))
      (define current? (eq? d active))
      (define alpha (series-opacity sc node (observation-group d)))
      (when (> alpha 0)
        (canvas/with ([opacity alpha])
          (case shape
            [(sector)
             (let* ([edge (if current? (+ size 4) size)]
                    [inner (if (and current? (> r 0)) (max .01 (- r 2)) r)])
               (paint-sector x y inner edge start end paint)
               (when current? (canvas/arc x y (+ edge 3) start end 1.5 ink 'butt)))]
            [(rect)
             (tile x y (max .8 r) (max .8 size) 5
                   (if current? paint (mix surface paint .72)))
             (when (and current? (> (min r size) 6))
               (if (scene-horizontal? sc)
                   (tile (+ x 3) (+ y 3) (- r 6) 2 1 (mix ink paint .5))
                   (tile (+ x 3) (+ y 3) 2 (- size 6) 1 (mix ink paint .5))))]
            [else
             (when current? (dot x y (+ r 4) ink) (dot x y (+ r 2.5) surface))
             (if (eq? 'bubble (layer-spec-kind (observation-series d)))
                 (begin (dot x y r paint)
                        (when (> r 2) (dot x y (- r 1.6) (mix surface paint .45))))
                 (dot x y r paint))]))))
    (when (and (> w 0) (> h 0))
      (canvas/with ([clip (view/node-bounds node)])
        (tile 0 0 w h 17 surface)
        (when (eq? 'focus (view/interaction tree node))
          (tile 0 0 w h 17 (colors-accent style)) (tile 2 2 (- w 4) (- h 4) 15 surface))
        (cond
          [(or (< w 138) (< h 135))
           (center style (describe sc active) (* .5 w) (* .5 h) 13 ink 'medium w)]
          [else
           (center style name (* .5 w) 17 17 ink 'semibold (- w 14))
           (unless (and active (eq? (setting opts 'tooltip 'nearest) 'none))
             (center style (describe sc active) (* .5 w) 42 14
                     (if active (vector-ref (scene-paints sc) (observation-group active))
                         (colors-muted style)) 'medium (- w 12)))
           (each-mark sc node w h #t mark)]))))
  (define (legend-rows sc key toggle)
    (define style (scene-style sc))
    (define (item name i)
      (define checked? (vector-ref (scene-visible sc) i))
      (define tint (vector-ref (scene-paints sc) i))
      (view/paint-local (tree node w h)
        (view/size (layout/flex 1) 44
          (view/checkbox name name checked?
            (if toggle (toggle name) (list 'chart-toggle key name))))
        (let* ([state (view/interaction tree node)] [focus? (eq? state 'focus)]
               [base (colors-surface style)] [cy (* .5 h)] [muted (colors-muted style)])
          (tile 0 2 w (- h 4) 13 (if focus? (colors-accent style) base))
          (tile 2 4 (- w 4) (- h 8) 11
            (mix base tint (cond [(memq state '(pressed hover)) .24] [checked? .11] [else 0])))
          (dot 14 cy 5 (if checked? tint muted))
          (unless checked? (dot 14 cy 3 base))
          (when (> w 30)
            (center style name (+ 7 (* .5 w)) cy 13 (if checked? (colors-ink style) muted)
                    'medium (- w 29))))))
    (let loop ([xs (scene-names sc)] [remaining (length (scene-names sc))] [i 0] [out '()])
      (if (null? xs) (reverse out)
          (let* ([n (if (= remaining 4) 2 (min 3 remaining))]
                 [items (map (lambda (j) (item (list-ref xs j) (+ i j))) (iota n))])
            (loop (list-tail xs n) (- remaining n) (+ i n)
              (cons (view/size #f 44 (apply view/row (format "row:~a" i) 5 'center items)) out))))))
  (define (chart key . clauses)
    (define sc (prepare-scene clauses))
    (define opts (scene-opts sc))
    (define stops (scene-stops sc))
    (define count (vector-length stops))
    (define index (selected-stop sc))
    (define current (and (> count 0) (vector-ref stops index)))
    (define selection (setting opts 'selection #f))
    (define name (setting opts 'title (layer-spec-name (car (scene-layers sc)))))
    (define description (describe sc current))
    (define legend (setting opts 'legend '(none () #f)))
    (define zoom (setting opts 'zoom #f))
    (define (choose d)
      (and d (if selection ((caddr selection) (data-name d) (observation-index d))
                 (list 'chart-select key (data-name d) (observation-index d)))))
    (define (send i) (choose (vector-ref stops i)))
    (define (tap node x y)
      (let ([b (view/node-bounds node)])
        (choose (hit sc node (layout/width b) (layout/height b) x y))))
    (define (pinch k from old-y to y)
      (if (procedure? zoom) (zoom k from to) (list 'chart-zoom key k from to)))
    (define control
      (view/accessible-description description
        (cond [(zero? count) (view/label key name)]
              [(= count 1) (view/button key name (send 0))]
              [else (view/slider-mapping
                     ;; A generic horizontal slider cannot infer a 2D hit.
                     ;; Hover previews while moving. Commit exact taps only.
                     (lambda (node x) index)
                     (view/slider key name index 0 (- count 1) 1 send))])))
    (define plot
      (view/paint-local (tree node w h)
        (with-fades sc
          (let ([target (view/on-point tap (view/track-pointer control))])
            (if zoom (view/on-pinch pinch target) target)))
        (draw-scene sc tree node w h current)))
    (define rows (if (eq? 'none (car legend)) '() (legend-rows sc key (caddr legend))))
    (define body (view/size #f (layout/flex 1) plot))
    (if (null? rows) (view/size #f 264 plot)
        (view/size #f (+ 264 (* 48 (length rows)))
          (apply view/column (format "chart:~s" key) 4 'center
            (if (eq? (car legend) 'top) (append rows (list body)) (cons body rows))))))
)
