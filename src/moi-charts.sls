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
          pie doughnut polar-area linear-scale log-scale
          calendar-scale category-scale grid-lines tick-style point-shape
          line-style gradient tooltip-view custom-scale renderer
          data-labels drawing interaction prepare inspect-sample
          select-sample locate rows snapshot candlesticks
          ohlc box-plot waterfall histogram heatmap
          matrix-labels slice-gap slice-expand slice-outline bar-indicator
          hover-animation hover-highlight)
  (import (chezscheme) (except (moi-charts scale) zoom) (prefix (moi theme) theme/)
          (prefix (moi canvas) canvas/) (prefix (moi layout) layout/)
          (prefix (moi view) view/) (prefix (moi motion) motion/))

  (define bounds layout/bounds)
  (define pi (acos -1))
  (define (clamp x low high) (max low (min x high)))
  (define (color? v) (and (fixnum? v) (<= 0 v #xffffff)))
  (define (text? v) (and (string? v) (<= 1 (string-length v) 8192)
                         (not (memv #\nul (string->list v)))))
  ;; The same layout drives screen painting, point lookup and file output.
  ;; Capture is local to the calling thread, unwinds on errors and never
  ;; retains the live view, fonts, callbacks or transient pointer state.
  (define recording (make-thread-parameter #f))
  (define (emit . command) ((recording) command))
  (define (rect-list box)
    (list (layout/x box) (layout/y box) (layout/width box) (layout/height box)))
  (define-syntax scoped
    (syntax-rules ()
      [(_ ([tag setting]) body ...)
       (let ([v setting] [draw (lambda () body ...)])
         (if (recording)
             (begin (emit 'tag (if (eq? 'tag 'clip) (rect-list v) v)) (draw) (emit 'end))
             (canvas/with ([tag v]) (draw))))]))
  (define (draw-box b r paint)
    (if (recording) (emit 'box (rect-list b) r paint)
        (canvas/rounded-rect b r paint)))
  (define (draw-line x y a b width paint)
    (if (recording) (emit 'path (list (list x y) (list a b)) width paint #f)
        (canvas/line x y a b width paint)))
  (define (draw-path points width paint)
    (if (recording) (emit 'path points width paint #f)
        (canvas/polyline points width paint)))
  (define (draw-stroke points width paint cap join closed?)
    (if (recording) (emit 'path points width paint closed?)
        (canvas/stroke-path points width paint cap join closed?)))
  (define (draw-fill points paint)
    (if (recording) (emit 'fill points paint) (canvas/fill-path points paint)))
  (define (draw-gradient dir a b)
    (if (recording) (list dir a b) (canvas/linear-gradient dir a b)))
  (define (draw-arc cx cy radius start end width paint . cap)
    (if (recording)
        (let ([n (max 4 (min 2048 (exact (ceiling (* (abs (- end start)) (sqrt radius) 2)))))])
          (emit 'path
            (map (lambda (i)
                   (let ([a (+ start (* (- end start) (/ i n)))])
                     (list (+ cx (* radius (cos a))) (+ cy (* radius (sin a)))))) (iota (+ n 1)))
            width paint #f))
        (apply canvas/arc cx cy radius start end width paint cap)))
  (define (draw-text x y size paint text font weight)
    (if (recording)
        (let ([b (canvas/measure-text size text font weight)])
          (emit 'text (+ x (* .5 (layout/width b))) (+ y (* .5 (layout/height b)))
                size paint text weight (layout/width b)))
        (canvas/label x y size paint text font weight)))
  (define (offscreen? node) (memq node '(ltr rtl)))
  (define (reading-direction node) (if (offscreen? node) node (view/node-direction node)))
  (define (frame-box node w h)
    (if (offscreen? node) (bounds 0 0 w h) (view/node-bounds node)))

  (define (tile x y w h radius paint)
    (when (and (> w 0) (> h 0))
      (draw-box (bounds x y w h) (min radius (* .5 w) (* .5 h)) paint)))
  (define (dot x y r paint) (tile (- x r) (- y r) (+ r r) (+ r r) r paint))
  ;; Keep the public line painter usable for arbitrarily long sequences.
  ;; Share the last point when a trace exceeds the native batch limit.
  (define (path points width paint)
    (let loop ([xs points] [count 0] [out '()])
      (cond [(null? xs) (when (> count 1) (draw-path (reverse out) width paint))]
            [(= count 512) (draw-path (reverse out) width paint)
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
        (draw-text (- x (* .5 (layout/width b))) (- y (* .5 (layout/height b)))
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
    (fields kind name data color side mode segments options))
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
  ;; Widths are logical pixels. Zero disables a visual effect independently
  ;; of hit testing, accessible descriptions and selection events.
  (define (dimension name v maximum)
    (unless (and (finite-number? v) (<= 0 v maximum))
      (error name "expected a finite value between zero and the limit" v maximum))
    v)
  (define (slice-gap width) (make-clause 'slice-gap (dimension 'slice-gap width 32)))
  (define (slice-expand width) (make-clause 'slice-expand (dimension 'slice-expand width 24)))
  (define (decoration name width rgb)
    (unless (or (not rgb) (color? rgb)) (error name "expected RGB color or #f" rgb))
    (make-clause name (cons (dimension name width 12) rgb)))
  (define slice-outline
    (case-lambda
      [(width) (slice-outline width #f)]
      [(width rgb) (decoration 'slice-outline width rgb)]))
  (define bar-indicator
    (case-lambda
      [(width) (bar-indicator width #f)]
      [(width rgb) (decoration 'bar-indicator width rgb)]))
  (define (hover-highlight amount)
    (make-clause 'hover-highlight (dimension 'hover-highlight amount 1)))
  (define hover-animation
    (case-lambda
      [(seconds) (hover-animation seconds 'ease-out)]
      [(seconds easing)
       (unless (memq easing '(linear ease-in ease-out ease-in-out))
         (error 'hover-animation "expected linear, ease-in, ease-out or ease-in-out" easing))
       (make-clause 'hover-animation (cons (dimension 'hover-animation seconds 5) easing))]))
  (define (tooltip mode) (one-of 'tooltip mode '(nearest shared none)))
  ;; Declarative scales keep the caller's raw values and formatters separate
  ;; from the coordinates used by the marks. An axis fixes the window.
  (define-record-type scale-spec (fields kind unit intervals axis format))
  ;; Extension callbacks return portable commands. They receive local
  ;; coordinates, never the canvas or a node with a frame-limited lifetime.
  (define (hook type draw count)
    (unless (callback? draw count) (error type "wrong callback arity" count))
    (make-clause type draw))
  (define (renderer draw) (hook 'renderer draw 4))
  (define (data-labels format) (hook 'data-labels format 3))
  (define (interaction score) (hook 'interaction score 5))
  (define (drawing phase draw)
    (unless (memq phase '(underlay overlay)) (error 'drawing "expected underlay or overlay"))
    (hook phase draw 6))
  (define (custom-scale fixed transform)
    (unless (and (ticks? fixed) (callback? transform 1))
      (error 'custom-scale "expected an axis and an increasing function"))
    (make-scale-spec 'custom transform (ticks-intervals fixed) fixed (ticks-formatter fixed)))
  (define (custom? spec) (and (scale-spec? spec) (eq? (scale-spec-kind spec) 'custom)))
  (define (mapped spec v)
    (let ([result ((scale-spec-unit spec) v)])
      (unless (finite-number? result) (error 'custom-scale "expected finite coordinates" v))
      result))
  (define (check-transform spec numbers ticks)
    (let loop ([xs (list-sort < (append numbers ticks))] [old #f] [p #f])
      (unless (null? xs)
        (let* ([x (car xs)] [next (mapped spec x)])
          (when (and old (< old x) (>= p next))
            (error 'custom-scale "coordinates must strictly increase" old x))
          (loop (cdr xs) x next)))))
  (define (paint-commands style commands)
    (define (bad) (error 'drawing "expected dot, line, box or label commands"))
    (unless (and (list? commands) (<= (length commands) 4096)) (bad))
    (for-each
      (lambda (c)
        (unless (and (list? c) (pair? c)) (bad))
        (let ([a (cdr c)])
          (define (check n)
            (unless (and (= (+ n 1) (length a)) (color? (list-ref a n))
                         (for-all finite-number? (list-head a n))) (bad)))
          (case (car c)
            [(dot) (check 3) (apply dot a)]
            [(line) (check 5) (apply draw-line a)]
            [(box) (check 5) (apply tile a)]
            [(label)
             (unless (and (= (length a) 5) (text? (car a)) (for-all finite-number? (list-head (cdr a) 3))
                          (<= 6 (list-ref a 3) 96) (color? (list-ref a 4))) (bad))
             (center style (car a) (cadr a) (caddr a) (cadddr a) (list-ref a 4) 'medium 256)]
            [else (bad)]))) commands))
  (define (scale-option who kind unit options)
    (let* ([limit (if (null? options) 4 (car options))]
           [fmt (and (= (length options) 2) (cadr options))])
      (unless (or (and (ticks? limit) (null? (cdr options)))
                  (and (fixnum? limit) (<= 1 limit 64)
                       (or (< (length options) 2) (callback? fmt 1))))
        (error who "expected optional interval count and formatter, or a fixed axis"))
      (make-scale-spec kind unit (if (ticks? limit) (ticks-intervals limit) limit)
        (and (ticks? limit) limit) (if (ticks? limit) (ticks-formatter limit) fmt))))
  (define (linear-scale . options) (scale-option 'linear-scale 'linear #f options))
  (define (log-scale . options) (scale-option 'log-scale 'log #f options))
  (define (calendar-scale unit . options)
    (unless (memq unit '(auto second minute hour day week month year))
      (error 'calendar-scale "expected auto, second, minute, hour, day, week, month or year"))
    (scale-option 'calendar-scale 'calendar unit options))
  (define category-scale
    (case-lambda
      [(names) (category-scale names 1)]
      [(names stride)
       (unless (and (fixnum? stride) (positive? stride))
         (error 'category-scale "expected positive label stride"))
       (make-clause 'categories (cons (clause-value (labels names)) stride))]))
  (define grid-lines
    (case-lambda
      [(direction) (grid-lines direction #f)]
      [(direction rgb)
       (unless (and (memq direction '(x y both none)) (or (not rgb) (color? rgb)))
         (error 'grid-lines "expected x, y, both or none and an optional RGB color"))
       (make-clause 'grid-lines (cons direction rgb))]))
  (define tick-style
    (case-lambda
      [(size) (tick-style size #f)]
      [(size rgb)
       (unless (and (finite-number? size) (<= 8 size 48) (or (not rgb) (color? rgb)))
         (error 'tick-style "expected size 8 to 48 and an optional RGB color"))
       (make-clause 'tick-style (cons size rgb))]))
  (define point-shape
    (case-lambda
      [(shape) (point-shape shape 4)]
      [(shape radius)
       (unless (and (memq shape '(circle square diamond triangle none))
                    (finite-number? radius) (<= 1 radius 12))
         (error 'point-shape "expected circle, square, diamond, triangle or none and radius 1 to 12"))
       (make-clause 'point-shape (cons shape radius))]))
  (define line-style
    (case-lambda
      [(width) (line-style width #f #f)]
      [(width dash gap)
       (unless (and (finite-number? width) (<= .5 width 16)
                    (or (and (not dash) (not gap))
                        (and (finite-number? dash) (finite-number? gap)
                             (<= 1 dash 1024) (<= 1 gap 1024))))
         (error 'line-style "expected width 0.5 to 16 and optional dash and gap lengths 1 to 1024"))
       (make-clause 'line-style (list width dash gap))]))
  (define (gradient start end)
    (unless (and (color? start) (color? end)) (error 'gradient "expected two RGB colors"))
    (make-clause 'gradient (cons start end)))
  (define (tooltip-view render)
    (unless (callback? render 3) (error 'tooltip-view "expected (series index description) view builder"))
    (make-clause 'tooltip-view render))
  (define animate
    (case-lambda
      [(mode) (one-of 'animate mode '(spring tween none))]
      [(mode seconds easing)
       (unless (eq? mode 'tween) (error 'animate "duration and easing apply to tween"))
       (make-clause 'animate (motion/tween seconds easing))]))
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
    (cond [(and (clause? scale) (eq? (clause-tag scale) 'categories)) scale]
          [(or (ticks? scale) (scale-spec? scale)
               (and (clause? scale) (eq? (clause-tag scale) 'time-scale)))
           (make-clause 'x-axis scale)]
          [else (error 'x-axis "expected axis, numeric, category or time scale")]))
  (define (y-axis side . options)
    (define (value-scale? opt)
      (or (ticks? opt) (and (scale-spec? opt) (memq (scale-spec-kind opt) '(linear log custom)))))
    (unless (memq side '(left right)) (error 'y-axis "expected left or right"))
    (let ([scales (filter value-scale? options)])
      (when (> (length scales) 1) (error 'y-axis "expected at most one axis"))
      (make-clause side (cons (and (pair? scales) (car scales))
        (setting (options-of 'y-axis '(unit) (remp value-scale? options)) 'unit "")))))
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
      (case kind [(line) '(color curve axis-side line-style point-shape gradient renderer data-labels)]
        [(radar) '(color line-style point-shape gradient)] [(bar) '(color gradient axis-side data-labels)]
        [(scatter) '(color axis-side point-shape renderer data-labels)]
        [(pie doughnut polar) '()] [else '(color axis-side renderer data-labels)]) options))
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
      (when (and (eq? kind 'scatter) (eq? (car (setting opts 'point-shape '(circle))) 'none))
        (error 'scatter "scatter points must be visible"))
      (make-layer-spec kind (string->immutable-string name) (list->vector ps)
        (setting opts 'color #f) (setting opts 'axis-side 'left) mode
        (and (eq? kind 'line)
             ;; Interpolate display geometry in floating point. Keep raw
             ;; coordinates and large timestamp differences exact.
             (xy-segments
               (if (eq? mode 'monotone)
                   (map (lambda (p) (list (car p) (inexact (cadr p)))) ps)
                   ps) mode)) opts)))
  (define (line-series name samples . options) (make-series 'line name samples options))
  (define (bar-series name samples . options) (make-series 'bar name samples options))
  (define (scatter-series name samples . options) (make-series 'scatter name samples options))
  (define (bubble-series name samples . options) (make-series 'bubble name samples options))
  (define (radar name samples . options) (make-series 'radar name samples options))
  (define (pie name samples) (make-series 'pie name samples '()))
  (define (doughnut name samples) (make-series 'doughnut name samples '()))
  (define (polar-area name samples) (make-series 'polar name samples '()))

  ;; An observation always refers to the source sample. A legend entry controls
  ;; one whole series, or one sector when a single series is partitioned.
  ;; Specialized marks still participate in the same scene, hit tests,
  ;; visibility, keyboard stops and portable output. Keep the supplied
  ;; observations separate from their projected display coordinates.
  (define (special? k) (memq k '(candlesticks ohlc box-plot waterfall histogram heatmap)))
  (define (extended kind name points options extra)
    (define opts (append extra (options-of kind (if (eq? kind 'heatmap) '(color matrix-labels) '(color axis-side)) options)))
    (unless (and (text? name) (pair? points)) (error kind "expected name and nonempty data"))
    (make-layer-spec kind (string->immutable-string name) (list->vector points)
      (setting opts 'color #f) (setting opts 'axis-side 'left) 'linear #f opts))
  (define (interval-layer kind name samples options)
    (define box? (eq? kind 'box-plot))
    (unless (list? samples) (error kind "expected a list of observations"))
    (let loop ([ps samples] [last #f] [out '()])
      (if (null? ps) (extended kind name (reverse out) options '())
          (let ([p (car ps)])
            (unless (and (list? p) (= (length p) (if box? 6 5)) (for-all finite-number? p)
                         (or (not last) (< last (car p)))
                         (if box? (apply <= (cdr p))
                             (let ([low (cadddr p)] [high (caddr p)])
                               (and (<= low (cadr p) high) (<= low (list-ref p 4) high)))))
              (error kind (if box? "expected increasing X and ordered five-number summaries"
                              "expected increasing X, open and close within low and high") p))
            (loop (cdr ps) (car p)
              (cons (cons* (car p) (list-ref p (if box? 3 4)) (map values (cdr p))) out))))))
  (define (candlesticks name samples . options) (interval-layer 'candlesticks name samples options))
  (define (ohlc name samples . options) (interval-layer 'ohlc name samples options))
  (define (box-plot name samples . options) (interval-layer 'box-plot name samples options))
  (define (waterfall name changes . options)
    (unless (and (list? changes) (for-all finite-number? changes))
      (error 'waterfall "expected finite signed changes"))
    (let loop ([xs changes] [i 0] [total 0] [out '()])
      (if (null? xs) (extended 'waterfall name (reverse out) options '())
          (let ([next (+ total (car xs))])
            (unless (finite-number? next) (error 'waterfall "nonfinite running total"))
            (loop (cdr xs) (+ i 1) next (cons (list i next total (car xs)) out))))))
  (define (histogram name samples bins . options)
    (unless (and (pair? samples) (list? samples) (for-all finite-number? samples)
                 (fixnum? bins) (<= 1 bins 4096))
      (error 'histogram "expected numeric samples and 1 to 4096 bins"))
    (let* ([min-x (exact (apply min samples))] [max-x (exact (apply max samples))]
           [single? (= min-x max-x)] [n (if single? 1 bins)]
           [low (if single? (- min-x 1/2) min-x)] [step (if single? 1 (/ (- max-x min-x) n))]
           [counts (make-vector n 0)])
      (for-each
        (lambda (x)
          (let ([i (min (- n 1) (floor (/ (- (exact x) low) step)))])
            (vector-set! counts i (+ 1 (vector-ref counts i))))) samples)
      (extended 'histogram name
        (map (lambda (i)
               (let ([a (+ low (* i step))])
                 (list (+ a (/ step 2)) (vector-ref counts i) a (+ a step)))) (iota n))
        options (list (cons 'originals (map values samples))))))
  (define (matrix-labels columns rows)
    (make-clause 'matrix-labels
      (cons (clause-value (labels columns)) (clause-value (labels rows)))))
  (define (cell-name layer x y)
    (let ([names (series-style layer 'matrix-labels #f)])
      (if names
          (string-append (vector-ref (car names) x) " · " (vector-ref (cdr names) y))
          (format "Column ~a · Row ~a" x y))))
  (define (heatmap name matrix . options)
    (unless (and (pair? matrix) (list? matrix) (pair? (car matrix)) (list? (car matrix))
                 (for-all (lambda (row) (and (list? row) (= (length row) (length (car matrix)))
                                            (for-all finite-number? row))) matrix))
      (error 'heatmap "expected a rectangular matrix of finite values"))
    (let* ([xs (iota (length (car matrix)))] [ys (iota (length matrix))]
           [points (apply append
                     (map (lambda (row y) (map (lambda (x val) (list x y val)) xs row)) matrix ys))]
           [values (map caddr points)])
      (let ([names (setting (options-of 'heatmap '(color matrix-labels) options) 'matrix-labels #f)])
        (when (and names (or (not (= (vector-length (car names)) (length xs)))
                             (not (= (vector-length (cdr names)) (length ys)))))
          (error 'matrix-labels "expected one label per column and row")))
      (extended 'heatmap name points options
        (list (cons 'dimensions (cons (length xs) (length ys)))
              (cons 'intensity (cons (apply min values) (apply max values)))))))
  (define-record-type observation (fields series index group point))
  (define (data-name d) (layer-spec-name (observation-series d)))
  (define (data-x d) (car (observation-point d)))
  (define (data-y d) (cadr (observation-point d)))
  (define (kind-of d) (layer-spec-kind (observation-series d)))
  (define (y-values d)
    (let ([p (observation-point d)])
      (case (kind-of d)
        [(candlesticks ohlc box-plot) (cddr p)]
        [(waterfall) (list (cadr p) (caddr p))]
        [else (list (cadr p))])))
  (define (matrix-axis count)
    (let ([step (max 1 (ceiling (/ count 12)))])
      (cons (cons -1/2 (- count 1/2))
        (map (lambda (i) (* i step)) (iota (ceiling (/ count step)))))))
  (define (raw-point d)
    (let ([p (observation-point d)])
      (case (kind-of d)
        [(candlesticks ohlc box-plot) (cons (car p) (map values (cddr p)))]
        [(waterfall) (list (car p) (cadddr p))]
        [else (map values p)])))
  (define (summary-for d)
    (let ([p (observation-point d)])
      (define (parts fields values)
        (apply string-append
          (map (lambda (field value) (string-append field " " (tick-text value) "  ")) fields values)))
      (case (kind-of d)
        [(candlesticks ohlc) (parts '("O" "H" "L" "C") (cddr p))]
        [(box-plot) (parts '("Min" "Q1" "Median" "Q3" "Max") (cddr p))]
        [(waterfall) (parts '("Change" "Total") (list (cadddr p) (cadr p)))]
        [(heatmap) (tick-text (caddr p))]
        [(histogram) (parts '("From" "To" "Count") (list (caddr p) (cadddr p) (cadr p)))]
        [else #f])))
  (define (sector? kind) (memq kind '(pie doughnut polar)))
  (define swatches '#(#x86abff #xff847e #x68dccc #xffc56d #xc0a1ff #x66bbef))
  (define (pick-color v i) (vector-ref v (mod i (vector-length v))))
  (define (different? strings)
    (let ([seen (make-hashtable string-hash string=?)])
      (for-all (lambda (s)
                 (and (not (hashtable-contains? seen s))
                      (begin (hashtable-set! seen s #t) #t))) strings)))
  (define (tick-text value)
    (cond [(integer? value) (number->string (exact value))]
          [(< (abs value) .01) (number->string (inexact value))]
          [else (let ([rounded (/ (exact (round (* value 100))) 100)])
                  (if (integer? rounded) (number->string rounded) (number->string (inexact rounded))))]))
  (define (logarithmic? scale)
    (and (scale-spec? scale) (eq? 'log (scale-spec-kind scale))))
  (define (calendar? scale)
    (and (scale-spec? scale) (eq? 'calendar (scale-spec-kind scale))))
  (define (scale-text spec value fallback)
    (cond [(ticks? spec) (tick-label spec value)]
          [(and (scale-spec? spec) (scale-spec-format spec))
           (let ([s ((scale-spec-format spec) value)])
             (unless (text? s) (error 'chart "expected nonempty scale label"))
             s)]
          [(calendar? spec) (calendar-label value)]
          [(and (scale-spec? spec) (eq? fallback tick-text)) (plain value)]
          [else (fallback value)]))
  (define (automatic-ticks spec lo hi)
    (let ([count (scale-spec-intervals spec)])
      (case (scale-spec-kind spec)
        [(log) (log-ticks lo hi count)]
        [(calendar) (calendar-ticks lo hi (scale-spec-unit spec) count)]
        [else (linear-ticks lo hi count)])))
  (define (axis-plan spec numbers baseline? fallback)
    (define fixed (if (scale-spec? spec) (scale-spec-axis spec) spec))
    (define (tick-values limits)
      (let ([count (if (ticks? fixed) (ticks-intervals fixed) 4)])
        (map (lambda (i) (at-fraction limits (/ i count))) (iota (+ count 1)))))
    (cond
      [(scale-spec? spec)
       (let* ([log? (logarithmic? spec)] [calendar (calendar? spec)]
              [seed (cond [baseline? 0] [(pair? numbers) (car numbers)] [log? 1] [else 0])]
              [lo (if fixed (ticks-low fixed) (fold-left min seed numbers))]
              [hi (if fixed (ticks-high fixed) (fold-left max seed numbers))])
         (when (and log? (or baseline? (<= lo 0) (exists (lambda (v) (<= v 0)) numbers)))
           (error 'log-scale "expected positive samples and bounds without a zero baseline"))
         (when (and calendar
                    (not (for-all (lambda (v)
                                    (and (integer? v) (exact? v) (<= -62135596800 v 253402300799)))
                                  numbers)))
           (error 'calendar-scale "use whole UTC seconds in years 1 through 9999"))
         (let* ([values (cond [(and fixed (not log?) (not calendar)) (tick-values (cons lo hi))]
                             [(and fixed log?)
                              (let ([n (ticks-intervals fixed)])
                                (map (lambda (i)
                                       (cond [(= i 0) lo] [(= i n) hi]
                                             [else
                                              (let* ([power (/ (* i (- (log hi) (log lo))) (* n (log 10)))]
                                                     [integer (round power)])
                                                (if (< (abs (- power integer)) 1e-12)
                                                    (* lo (expt 10 (exact integer)))
                                                    (exp (+ (log lo) (* power (log 10))))))]))
                                     (iota (+ 1 n))))]
                             [else (automatic-ticks spec lo hi)])]
                [limits (if fixed (cons lo hi) (cons (car values) (car (last-pair values))))])
           (when (custom? spec) (check-transform spec numbers values))
           (cons limits
             (if (and calendar fixed)
                 (let ([inside (filter (lambda (x) (within? limits x)) values)])
                   (if (null? inside) (list lo hi) inside))
                 values))))]
      [else (let ([limits (if (ticks? fixed) (cons (ticks-low fixed) (ticks-high fixed)) (fallback))])
              (cons limits (tick-values limits)))]))
  (define (projection spec limits)
    (cond
      [(custom? spec)
       (let ([range (cons (mapped spec (car limits)) (mapped spec (cdr limits)))])
         (lambda (v) (position-in range (mapped spec v))))]
      [(logarithmic? spec)
        (let* ([base (log (car limits))] [span (- (log (cdr limits)) base)])
          (unless (positive? span) (error 'log-scale "log domain is too narrow"))
          (lambda (v) (/ (- (log v) base) span)))]
      [else (lambda (v) (position-in limits v))]))
  (define (x-caption scale x)
    (cond [(or (scale-spec? scale) (ticks? scale)) (scale-text scale x tick-text)]
          [(clause? scale)
           (let* ([seconds (exact (round (* (abs x)
                            (case (clause-value scale) [(second) 1] [(minute) 60] [else 3600]))))]
                  [hours (div seconds 3600)] [minutes (mod (div seconds 60) 60)])
             (string-append (if (< x 0) "-" "")
               (if (> hours 0) (format "~a:~2,'0d:" hours minutes) (format "~2,'0d:" minutes))
               (format "~2,'0d" (mod seconds 60))))]
          [else (tick-text x)]))
  ;; Pick four evenly spaced ticks from rounded multiples, reserving zero for bars.
  (define (data-range numbers zero?)
    (cond [(null? numbers) '(0 . 1)]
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
    (fields opts layers style kind names paints visible groups stops xr yl yr horizontal? x-ticks left-ticks right-ticks))
  (define (prepare-scene parts)
    (define layers (filter layer-spec? parts))
    (define raw (options-of 'chart
      '(title chart-theme labels slice-colors orientation tooltip animate selection legend
              left right x-axis zoom categories tick-style grid-lines tooltip-view underlay overlay interaction
              slice-gap slice-expand slice-outline bar-indicator hover-animation hover-highlight)
      (remp layer-spec? parts)))
    (define opts
      (let ([categories (setting raw 'categories #f)])
        (when (and categories (assq 'labels raw)) (error 'chart "choose labels or category-scale"))
        (if categories (cons* (cons 'labels (car categories)) (cons 'stride (cdr categories)) raw) raw)))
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
    (define matrix (and (eq? kind 'heatmap) (series-style (car layers) 'dimensions #f)))
    (define extended? (exists (lambda (s) (special? (layer-spec-kind s))) layers))
    (define (y-plan side)
      (let* ([points (filter (lambda (d) (on-side? side (observation-series d))) all)]
             [values (if extended? (apply append (map y-values points)) (map data-y points))]
             [spec (car (get side '(#f . "")))]
             [bars? (exists (lambda (s) (and (on-side? side s) (memq (layer-spec-kind s) '(bar waterfall histogram)))) layers)]
             [plan (axis-plan spec values (or bars? radial?)
                     (lambda () (data-range values (or bars? radial?))))]
             [range (car plan)])
        (unless (and (or (not bars?) (within? range 0))
                     (or (not radial?) (zero? (car range)))
                     (for-all (lambda (v) (within? range v)) values))
          (error 'chart "axis excludes observations or baseline" side))
        plan))
    ;; Histogram labels refer to actual bin boundaries. Do not lose half
    ;; of a terminal bin to an axis derived from centres, even for one bin.
    (define (bin-axis)
      (let* ([data (layer-spec-data (car layers))]
             [lo (caddr (vector-ref data 0))]
             [hi (cadddr (vector-ref data (- n 1)))]
             [scale (get 'x-axis #f)]
             [step (max 1 (ceiling (/ n 8)))])
        (if scale
            (let ([plan (axis-plan scale (list lo hi) #f (lambda () (cons lo hi)))])
              (unless (and (within? (car plan) lo) (within? (car plan) hi))
                (error 'histogram "axis excludes bin edges"))
              plan)
            (cons (cons lo hi)
              (append (map (lambda (i) (caddr (vector-ref data (* i step))))
                           (iota (ceiling (/ n step)))) (list hi))))))
    (define xp
      (cond [matrix (matrix-axis (car matrix))]
            [(eq? kind 'histogram) (bin-axis)]
            [else
      (if (or categories horizontal? radial?)
          (list (cons -.5 (- (max 1 n) .5)))
          (let* ([xs (map data-x all)] [scale (get 'x-axis #f)]
                 [bar? (exists (lambda (s) (memq (layer-spec-kind s) '(bar waterfall box-plot ohlc candlesticks))) layers)]
                 [plan (axis-plan scale xs #f
                         (lambda ()
                           (if (null? xs) '(0 . 1)
                               (let ([lo (fold-left min (car xs) xs)] [hi (fold-left max (car xs) xs)])
                                 (if (= lo hi) (cons (- (exact lo) 1/2) (+ (exact hi) 1/2))
                                     (cons lo hi))))))])
            ;; Pad automatic bar endpoints without moving the tick locations.
            (if (and bar? (pair? xs) (not (ticks? scale))
                     (not (and (scale-spec? scale) (scale-spec-axis scale)))
                     (not (logarithmic? scale)))
                (let* ([limits (car plan)] [gap (/ (- (cdr limits) (car limits)) (max 2 (* 2 (- n 1))))])
                  (cons (cons (- (car limits) gap) (+ (cdr limits) gap)) (cdr plan)))
                plan)))]))
    (define xr (car xp))
    (define lp (if matrix (matrix-axis (cdr matrix)) (y-plan 'left)))
    (define rp (and (exists (lambda (s) (on-side? 'right s)) layers) (y-plan 'right)))
    (when (and (exists (lambda (s) (memq (layer-spec-kind s) '(heatmap histogram))) layers)
               (or (> (length layers) 1) categories (and matrix (or (get 'left #f) (get 'right #f)
                                                                    (get 'x-axis #f) (get 'zoom #f)))))
      (error 'chart "histogram and heatmap require standalone numeric plots, with automatic axes for heatmaps"))
    (when (and (or horizontal? radial?) (or (get 'underlay #f) (get 'overlay #f)))
      (error 'drawing "drawing hooks require vertical Cartesian axes"))
    (when (and radial? (custom? (car (get 'left '(#f)))))
      (error 'custom-scale "radial scales are linear"))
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
                        [else (or (special? k) (memq k '(bar line scatter bubble)))])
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
      xr (car lp) (and rp (car rp)) horizontal? (cdr xp) (cdr lp) (and rp (cdr rp))))
  (define (label-for sc d)
    (let ([opts (scene-opts sc)])
      (cond [(eq? (kind-of d) 'heatmap) (cell-name (observation-series d) (data-x d) (data-y d))]
            [(setting opts 'labels #f) => (lambda (v) (vector-ref v (observation-index d)))]
            [(or (sector? (scene-kind sc)) (eq? 'radar (scene-kind sc)))
             (number->string (+ 1 (observation-index d)))]
            [else (x-caption (setting opts 'x-axis #f) (data-x d))])))
  (define (value-for sc d)
    (let* ([axis (setting (scene-opts sc) (layer-spec-side (observation-series d)) '(#f . ""))]
           [suffix (cdr axis)])
      (string-append (scale-text (car axis) (data-y d) (lambda (v) (formatted (scene-style sc) v)))
        (if (string=? suffix "") "" (string-append " " suffix))
        (if (eq? (layer-spec-kind (observation-series d)) 'bubble)
            (string-append " × " (tick-text (caddr (observation-point d)))) ""))))
  (define (describe sc d)
    (define (part other) (string-append (data-name other) " " (or (summary-for other) (value-for sc other))))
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
    (if (and (not (offscreen? node)) (< i (vector-length channels)) (not (eq? 'none (setting (scene-opts sc) 'animate 'tween))))
        (clamp (view/animated node (vector-ref channels i)) 0 1)
        (if (vector-ref (scene-visible sc) i) 1 0)))
  (define (with-fades sc el)
    (let* ([mode (setting (scene-opts sc) 'animate 'tween)]
           [curve (cond [(motion/curve? mode) mode] [(eq? mode 'spring) (motion/spring 3 .85)] [else flow])]
           [visible (scene-visible sc)])
      (let loop ([i 0] [el el])
        (if (or (eq? mode 'none) (= i (min (vector-length visible) (vector-length channels)))) el
            (loop (+ i 1) (view/animate (vector-ref channels i)
                           (if (vector-ref visible i) 1 0) curve el))))))

  ;; Hit testing and paint visit the very same animated marks. The extra
  ;; arguments describe a circle, a rectangle, or an annular sector.
  (define (series-style s key fallback) (setting (layer-spec-options s) key fallback))
  (define (series-fill s across?)
    (let ([pair (series-style s 'gradient #f)])
      (and pair (draw-gradient (if across? 'horizontal 'vertical) (car pair) (cdr pair)))))
  (define (symbol-at shape x y r paint)
    (case shape
      [(square) (tile (- x r) (- y r) (* 2 r) (* 2 r) 1 paint)]
      [(diamond) (draw-fill (list (list x (- y r)) (list (+ x r) y)
                                         (list x (+ y r)) (list (- x r) y)) paint)]
      [(triangle) (draw-fill (list (list x (- y r)) (list (+ x r) (+ y r))
                                          (list (- x r) (+ y r))) paint)]
      [(none) (void)]
      [else (dot x y r paint)]))
  ;; Continue dash phase across corners and interpolation samples. Segment
  ;; lengths are in local view units, independent of pixel density.
  (define (stroke-series s points paint width closed?)
    (let* ([style (series-style s 'line-style #f)]
           [width (if style (car style) width)] [dash (and style (cadr style))])
      (cond
        [(or (null? points) (null? (cdr points))) (void)]
        [(not dash) (if closed? (draw-stroke points width paint 'round 'round #t)
                         (path points width paint))]
        [else
         (let ([gap (caddr style)])
           (let loop ([xs (if closed? (append points (list (car points))) points)]
                      [on? #t] [remaining dash])
             (unless (null? (cdr xs))
               (let* ([a (car xs)] [b (cadr xs)] [dx (- (car b) (car a))] [dy (- (cadr b) (cadr a))]
                      [len (sqrt (+ (* dx dx) (* dy dy)))])
                 (let split ([pos 0] [on? on?] [remaining remaining])
                   (if (< (- len pos) 1e-6) (loop (cdr xs) on? remaining)
                       (let* ([step (min remaining (- len pos))] [next (+ pos step)])
                         (when (and on? (> step 1e-6))
                           (draw-line (+ (car a) (* dx (/ pos len))) (+ (cadr a) (* dy (/ pos len)))
                                        (+ (car a) (* dx (/ next len))) (+ (cadr a) (* dy (/ next len)))
                                        width paint))
                         (if (>= step remaining)
                             (split next (not on?) (if on? gap dash))
                             (loop (cdr xs) on? (- remaining step))))))))))])))
  (define (under-line points bottom fill)
    ;; Limit each polygon to the canvas path budget, sharing the edge.
    (define (chunk reverse-points)
      (let ([start (car (last-pair reverse-points))] [end (car reverse-points)])
        (when (< (car start) (car end))
          (draw-fill
            (cons (list (car start) bottom)
                  (reverse (cons (list (car end) bottom) reverse-points))) fill))))
    (let loop ([ps points] [count 0] [acc '()])
      (cond [(null? ps) (when (> count 1) (chunk acc))]
            [(= count 510) (chunk acc) (loop ps 1 (list (car acc)))]
            [else (loop (cdr ps) (+ count 1) (cons (car ps) acc))])))
  (define (grid-mode opts) (car (setting opts 'grid-lines '(y . #f))))
  (define (grid-color opts style alpha)
    (or (cdr (setting opts 'grid-lines '(y . #f)))
        (mix (colors-surface style) (colors-muted style) alpha)))
  (define (label-size opts node)
    (car (setting opts 'tick-style (cons (min 48 (max 12 (- (if (offscreen? node) 14 (caption-size node)) 2))) #f))))
  (define (label-color opts style)
    (or (cdr (setting opts 'tick-style '(12 . #f))) (colors-muted style)))
  (define (radial-marks sc node w h draw? visit)
    (define kind (scene-kind sc))
    (define style (scene-style sc))
    (define cx (* .5 w))
    (define cy (+ 55 (* .5 (- h 55))))
    (define radar? (eq? kind 'radar))
    (define clearance
      (if radar? 0 (max 9 (+ 2 (setting (scene-opts sc) 'slice-expand 5)
                                (car (setting (scene-opts sc) 'slice-outline '(0 . #f)))))))
    (define radius (max 1 (min (- (* .5 w) (if radar? 53 (max 12 clearance)))
                                (- (* .5 (- h 55)) (if radar? 21 clearance)))))
    (define row (car (scene-groups sc)))
    (define n (length row))
    (define turn (* 2 pi))
    (define top (* -.5 pi))
    (define dir (if (eq? (reading-direction node) 'rtl) -1 1))
    (define (angle i) (+ top (* dir turn (/ i n))))
    (define (xy i r)
      (let ([a (angle i)]) (list (+ cx (* r (cos a))) (+ cy (* r (sin a))))))
    (define high (cdr (scene-yl sc)))
    (define opts (scene-opts sc))
    (define grid (grid-color opts style .24))
    (define size (label-size opts node))
    (define (levels) (map (lambda (v) (/ v high)) (filter positive? (scene-left-ticks sc))))
    (define (level d) (series-opacity sc node (observation-group d)))
    (define (weight d) (* (level d) (if (eq? kind 'polar) 1 (data-y d))))
    (define (spokes)
      (for-each
        (lambda (f)
          (draw-stroke (map (lambda (d) (xy (observation-index d) (* f radius))) row)
                              1 grid 'round 'round #t))
        (if (memq (grid-mode opts) '(y both)) (levels) '()))
      (for-each
        (lambda (d)
          (let* ([i (observation-index d)] [a (angle i)] [p (xy i radius)]
                 [x (+ (car p) (* 25 (cos a)))] [y (+ (cadr p) (* 12 (sin a)))])
            (when (or (not (assq 'grid-lines opts)) (memq (grid-mode opts) '(x both)))
              (draw-line cx cy (car p) (cadr p) 1 grid))
            (when (and (<= n 10) (zero? (mod i (setting opts 'stride 1)))
                       (<= size 22) (>= (* turn radius) (* n size 3.2)))
              (center style (label-for sc d) x y size (label-color opts style) 'medium
                      (min 56 (- (* 2 (min x (- w x))) 2))))))
        row))
    (cond
      [radar?
       (when draw? (spokes))
       (for-each
         (lambda (group)
           (let* ([s (observation-series (car group))]
                  [alpha (level (car group))]
                  [paint (vector-ref (scene-paints sc) (observation-group (car group)))]
                  [points (map (lambda (d) (xy (observation-index d) (* radius (/ (data-y d) high)))) group)])
             (when (and draw? (> alpha 0))
               (scoped ([opacity alpha])
                 ;; A zero spoke can fold the contour onto its center.
                 (when (for-all (lambda (d) (> (data-y d) 0)) group)
                   (scoped ([opacity .17]) (draw-fill points (or (series-fill s #f) paint))))
                 (unless (for-all (lambda (d) (zero? (data-y d))) group)
                   (stroke-series s points paint 2.4 #t))))
             (for-each (lambda (d p) (visit d 'dot (car p) (cadr p) (cdr (series-style s 'point-shape '(circle . 4))) 0 0 0)) group points)))
         (scene-groups sc))]
      [else
       (let* ([hole (if (eq? kind 'doughnut) (* .66 radius) 0)]
              [total (fold-left (lambda (a d) (+ a (weight d))) 0 row)]
              [amount (fold-left (lambda (a d) (+ a (* (level d) (data-y d)))) 0 row)])
         (when (and draw? (eq? kind 'polar) (memq (grid-mode opts) '(both y)))
           (for-each (lambda (f) (draw-arc cx cy (* f radius) 0 turn 1 grid)) (levels)))
         (when (and draw? (or (zero? amount) (> hole 0)))
           (center style (formatted style amount) cx (- cy 7) 23 (colors-ink style) 'bold (* radius 1.14))
           (center style "Total" cx (+ cy 14) 13 (colors-muted style) 'medium radius))
         (when (> total 0)
           (let loop ([ds row] [start top])
             (unless (null? ds)
               (let* ([d (car ds)] [span (* turn (/ (weight d) total))]
                      [end (+ start (* dir span))]
                      [gap (if (>= span (- turn .00001)) 0 (min (* span .12) (/ (setting opts 'slice-gap 0) (* 2 radius))))]
                      [r (if (eq? kind 'polar) (* radius (/ (data-y d) high)) radius)])
                 (when (and (> r hole) (> span .000001))
                   (visit d 'sector cx cy hole r (+ (min start end) gap) (- (max start end) gap)))
                 (loop (cdr ds) end))))))]))
  (define (cartesian-marks sc node w h draw? visit)
    (define style (scene-style sc))
    (define opts (scene-opts sc))
    (define rtl? (eq? (reading-direction node) 'rtl))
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
    (define size (label-size opts node))
    (define margin (min (if across? (* 7 size) (* 4 size)) (* w (if across? .27 .2))))
    (define footer (max 26 (+ 5 (* 1.75 size))))
    (define left? (exists (lambda (s) (eq? (layer-spec-side s) 'left)) layers))
    (define left (+ pad (if left? margin 19)))
    (define right (- w pad (if right? margin 19)))
    (define width (- right left))
    (define top (+ (max 65 (+ 53 (* size .85))) pad))
    (define bottom (- h footer 4 pad))
    (define height (- bottom top))
    (define xr (scene-xr sc))
    (define labels (setting opts 'labels #f))
    (define muted (label-color opts style))
    (define grid (grid-color opts style .18))
    (define x-spec (setting opts 'x-axis #f))
    (define (spec side) (car (setting opts side '(#f . ""))))
    (define project-x (projection x-spec xr))
    (define project-left (projection (spec 'left) (scene-yl sc)))
    (define project-right (and right? (projection (spec 'right) (scene-yr sc))))
    (define (projection-y s) (if (eq? (layer-spec-side s) 'right) project-right project-left))
    (define (fx t) (+ left (* width (if rtl? (- 1 t) t))))
    (define (px x) (fx (project-x x)))
    (define (fy t) (- bottom (* height t)))
    (define (yr s) (if (eq? (layer-spec-side s) 'right) (scene-yr sc) (scene-yl sc)))
    (define (py s y) (fy ((projection-y s) y)))
    (define (cy x) (+ top (* height (project-x x))))
    (define matrix-names (series-style (car layers) 'matrix-labels #f))
    (define (x-label x)
      (cond [matrix-names (vector-ref (car matrix-names) x)]
            [labels (vector-ref labels (exact x))]
            [else (x-caption x-spec x)]))
    ;; Labels are measured in the same font and weight used for painting.
    ;; Keep a physical exclusion interval, including after RTL reversal
    ;; and clamping edge labels back inside the chart.
    (define (draw-labels values position format horizontal? side)
      (define font (colors-font style))
      (define limit (if horizontal? (min (- w 8) (* 10 size)) (max 1 (- margin 6))))
      (define (measure value)
        (let* ([text (canvas/fit-text (format value) size font limit 'medium)]
               [b (canvas/measure-text size text font 'medium)]
               [half (* .5 (if horizontal? (layout/width b) (layout/height b)))]
               [pos (position value)]
               [at (if horizontal? (clamp pos (+ half 4) (- w half 4)) pos)])
          (vector at half b text)))
      (define (clear? a b)
        (or (not a) (>= (abs (- (vector-ref a 0) (vector-ref b 0)))
                        (+ (vector-ref a 1) (vector-ref b 1) 6))))
      (define (draw label)
        (let ([at (vector-ref label 0)] [b (vector-ref label 2)] [text (vector-ref label 3)])
          (unless (string=? text "")
            (draw-text
              (- (if horizontal? at (if (eq? side 'right) (- w (* .5 margin)) (* .5 margin)))
                 (* .5 (layout/width b)))
              (- (if horizontal? (- h (* .5 footer)) at) (* .5 (layout/height b)))
              size muted text font 'medium))))
      ;; Reserve the final endpoint first, so a long penultimate label
      ;; cannot hide the axis maximum. Mirroring leaves distances unchanged.
      (when (pair? values)
        (let ([last (measure (car (last-pair values)))])
          (let loop ([xs values] [previous #f])
            (if (null? (cdr xs))
                (when (clear? previous last) (draw last))
                (let ([p (measure (car xs))])
                  (if (and (clear? previous p) (or (not previous) (clear? p last)))
                      (begin (draw p) (loop (cdr xs) p))
                      (loop (cdr xs) previous))))))))
    (define (value-axis side ticks project)
      (define (format v)
        (if matrix-names (vector-ref (cdr matrix-names) v) (scale-text (spec side) v tick-text)))
      (define (position v) ((if across? fx fy) (project v)))
      (when (and (memq (grid-mode opts) '(both y))
                 (or (eq? side 'left) (not left?)))
        (for-each
          (lambda (v)
            (let ([pos (position v)])
              (if across? (draw-line pos top pos bottom 1 grid)
                  (draw-line left pos right pos 1 grid))))
          ticks))
      (draw-labels ticks position format across? side))
    (define (ticks)
      (define (position x) (if across? (cy x) (px x)))
      (define xs
        (if (or labels across?)
            (let* ([n (length (car rows))] [requested (setting opts 'stride 1)]
                   [space (if across? height width)]
                   [budget (max 1 (floor (/ space (* size (if across? 1.6 2.8)))))]
                   [step (* requested (max 1 (exact (ceiling (/ n budget requested)))))])
              (map (lambda (i) (* step i)) (iota (ceiling (/ n step)))))
            (scene-x-ticks sc)))
      (when left? (value-axis 'left (scene-left-ticks sc) project-left))
      (when right? (value-axis 'right (scene-right-ticks sc) project-right))
      (when (memq (grid-mode opts) '(x both))
        (for-each
          (lambda (x)
            (let ([pos (position x)])
              (if across? (draw-line left pos right pos 1 grid)
                  (draw-line pos top pos bottom 1 grid))))
          xs))
      (draw-labels xs position x-label (not across?) 'left)
      (when (and (pair? bars) (within? (yr (car bars)) 0))
        (let ([base ((projection-y (car bars)) 0)])
          (if across? (draw-line (fx base) top (fx base) bottom 1.35 muted)
              (draw-line left (fy base) right (fy base) 1.35 muted)))))
    (define (line-points s run)
      (let ([visible (if (and (pair? run) (or (< (caar run) (car xr))
                                             (> (caar (last-pair run)) (cdr xr))))
                         (trim-run run (car xr) (cdr xr)) run)])
        (map (lambda (p) (list (px (car p)) (py s (cadr p)))) visible)))
    ;; Blend against the known chart surface before tessellation. A translucent
    ;; triangle mesh can double-blend shared edges on software renderers.
    ;; Keep these backgrounds underneath guides, bars and strokes.
    (define (backgrounds)
      (let loop ([xs layers] [j 0])
        (unless (null? xs)
          (let* ([s (car xs)] [pair (and (eq? (layer-spec-kind s) 'line)
                                         (series-style s 'gradient #f))]
                 [alpha (and pair (* .32 (series-opacity sc node j)))])
            (when (and alpha (> alpha 0))
              (let* ([surface (colors-surface style)]
                     [fill (draw-gradient 'vertical
                             (mix surface (car pair) alpha) (mix surface (cdr pair) alpha))])
                (for-each (lambda (run)
                            (let ([ps (line-points s run)])
                              (under-line (if rtl? (reverse ps) ps) (+ bottom 1) fill)))
                          (layer-spec-segments s)))))
          (loop (cdr xs) (+ 1 j)))))
    (define (interval d)
      (define s (observation-series d))
      (define p (observation-point d))
      (define i (observation-index d))
      (define v (layer-spec-data s))
      (define n (vector-length v))
      (define x (car p))
      (define k (layer-spec-kind s))
      (define (yy value) (py s value))
      (define (gap j)
        (if (or (< j 0) (>= j n)) width
            (abs (- (px (car (vector-ref v j))) (px x)))))
      (define (region x1 x2 y1 y2)
        (visit d 'rect (min x1 x2) (min y1 y2)
               (max 1 (abs (- x2 x1))) (max 1 (abs (- y2 y1))) yy (px x)))
      (case k
        [(heatmap)
         (let ([y (cadr p)])
           (region (px (- x 1/2)) (px (+ x 1/2)) (yy (- y 1/2)) (yy (+ y 1/2))))]
        [(histogram)
         (region (px (caddr p)) (px (cadddr p)) (yy (cadr p)) (yy 0))]
        [else
         (let* ([dx (* .36 (min 64 (gap (- i 1)) (gap (+ i 1))))]
                [values (y-values d)])
           (region (- (px x) dx) (+ (px x) dx) (yy (apply max values)) (yy (apply min values))))]))
    (define (draw-row s group j)
      (define kind (layer-spec-kind s))
      (define paint (vector-ref (scene-paints sc) j))
      (define opacity (series-opacity sc node j))
      (define (bar d)
        (let* ([v (layer-spec-data s)] [i (observation-index d)] [x (data-x d)]
               [gap (min (if (zero? i) +inf.0 (- (project-x x) (project-x (car (vector-ref v (- i 1))))))
                         (if (= (+ i 1) (vector-length v)) +inf.0 (- (project-x (car (vector-ref v (+ i 1)))) (project-x x))))]
               [space (* (if across? height width) (min .8 gap))]
               [count (length bars)] [slot (min 42 (/ (* .76 space) count))]
               [offset (* slot (- (- count (length (memq s bars))) (* .5 count)))] [size (* .89 slot)]
               [zero ((projection-y s) 0)] [value ((projection-y s) (data-y d))])
          (if across?
              (visit d 'rect (min (fx zero) (fx value)) (+ (cy x) offset)
                     (abs (- (fx zero) (fx value))) size 0 0)
              (visit d 'rect (+ (px x) offset) (min (fy zero) (fy value))
                     size (abs (- (fy zero) (fy value))) 0 0))))
      (when (positive? opacity)
        (when (and draw? (eq? kind 'line))
          (scoped ([opacity opacity])
            (for-each (lambda (run) (stroke-series s (line-points s run) paint 2.6 #f))
                      (layer-spec-segments s))))
        (for-each
          (lambda (d)
            (when (within? xr (data-x d))
              (cond [(bar? s) (bar d)] [(special? kind) (interval d)]
                [else
                  (visit d 'dot (px (data-x d)) (py s (data-y d))
                         (case kind [(bubble) (min pad (caddr (observation-point d)))]
                           [else (cdr (series-style s 'point-shape
                                         (if (eq? kind 'scatter) '(circle . 5) '(circle . 3.5))))]) 0 0 0)])))
          group)))
    (define (decorate phase)
      (let ([draw (setting opts phase #f)])
        (when draw
          (paint-commands style
            (draw px (lambda (value) (fy (project-left value))) left top right bottom)))))
    (define (marks)
      (for-each (lambda (is-bar?)
                  (for-each (lambda (s row i) (when (eq? is-bar? (bar? s)) (draw-row s row i)))
                            layers rows (iota (length rows))))
                '(#t #f)))
    (when (and (> width 2) (> height 2))
      (if draw?
          (let ([box (frame-box node w h)])
            (backgrounds)
            (ticks)
            (scoped ([clip (bounds (+ (layout/x box) left (- pad) -10) (+ (layout/y box) top (- pad) -10)
                                        (+ width 20 pad pad) (+ height 20 pad pad))])
              (decorate 'underlay)
              (marks)
              (decorate 'overlay)))
          (marks))))

  (define (each-mark sc node w h draw? visit)
    (when (and (>= w 138) (>= h 135))
      ((if (memq (scene-kind sc) '(pie doughnut polar radar)) radial-marks cartesian-marks)
       sc node w h draw? visit)))
  (define (hit sc node w h x y)
    (define strategy (setting (scene-opts sc) 'interaction #f))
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
              (when strategy
                (let* ([cx (if (eq? shape 'rect) (+ a (* c .5)) a)]
                       [cy (if (eq? shape 'rect) (+ b (* e .5)) b)]
                       [result (strategy (data-name d) (observation-index d) (- x cx) (- y cy) score)])
                  (unless (or (not result) (and (finite-number? result) (>= result 0)))
                    (error 'interaction "expected a nonnegative distance or #f"))
                  (set! score result)))
              (when (and score (<= score best)) (set! best score) (set! found d)))))))
    found)
  ;; Thick arc strokes can fold inward at a zero inner radius. Tessellate
  ;; disk slices directly, including a separate full-disk case.
  (define (paint-sector x y inner outer start end paint)
    (cond
      [(>= (- end start) (- (* 2 pi) .000001))
       (if (positive? inner)
           (draw-arc x y (* .5 (+ outer inner)) start end (- outer inner) paint 'butt)
           (dot x y outer paint))]
      [else
       (let* ([span (- end start)]
              [count (min 253 (max 2 (exact (ceiling (* span (sqrt (* 3 outer)))))))]
              [points (map (lambda (i)
                             (let ([a (+ start (* span (/ i count)))])
                               (list (+ x (* outer (cos a))) (+ y (* outer (sin a))))))
                           (iota (+ count 1)))])
         (draw-fill
           (if (positive? inner)
               (append points
                 (map (lambda (i)
                        (let ([a (- end (* span (/ i count)))])
                          (list (+ x (* inner (cos a))) (+ y (* inner (sin a))))))
                      (iota (+ count 1))))
               (cons (list x y) points)) paint))]))
  (define (draw-range sc d x y w h yy cx paint current? rtl?)
    (define k (kind-of d))
    (define p (observation-point d))
    (define surface (colors-surface (scene-style sc)))
    (define ink (colors-ink (scene-style sc)))
    (define down (mix paint #xff667d .85))
    (define right (+ x w))
    (define bottom (+ y h))
    (define (stroke x y a b color)
      (let ([width (if current? 3 2)])
        (tile (- (min x a) (* .5 width)) (- (min y b) (* .5 width))
          (+ width (abs (- x a))) (+ width (abs (- y b))) 1 color)))
    (when current?
      (tile (- x 2) (- y 3) (+ w 4) (+ h 6) 4 (mix surface ink .19)))
    (case k
      [(candlesticks ohlc)
       (let* ([open (yy (caddr p))] [close (yy (cadr p))]
              [color (if (>= open close) paint down)])
         (stroke cx y cx bottom color)
         (if (eq? k 'ohlc)
             (begin (stroke x open cx open color) (stroke cx close right close color))
             (tile x (min open close) w (max 2 (abs (- open close))) 2 color)))]
      [(box-plot)
       (let ([hi (yy (list-ref p 5))] [lo (yy (list-ref p 3))] [mid (yy (cadr p))])
         (stroke cx y cx bottom paint)
         (stroke (+ x (* w .22)) y (- right (* w .22)) y paint)
         (stroke (+ x (* w .22)) bottom (- right (* w .22)) bottom paint)
         (tile x hi w (max 1 (- lo hi)) 3 paint)
         (when (and (> w 2) (> (- lo hi) 4))
           (tile (+ x 1) (+ hi 1) (- w 2) (- lo hi 2) 2 (mix surface paint .32)))
         (stroke x mid right mid ink))]
      [(heatmap)
       (let* ([limits (series-style (observation-series d) 'intensity #f)]
              [f (if (= (car limits) (cdr limits)) .5 (position-in limits (caddr p)))]
              [pad (if (> (min w h) 9) 1 0)])
         (when current? (tile x y w h 4 ink))
         (let ([pad (if current? (min 3 (* .2 w) (* .2 h)) pad)])
           (tile (+ x pad) (+ y pad) (- w pad pad) (- h pad pad) 3
                 (mix surface paint (+ .1 (* .9 f))))))]
      [(histogram)
       (tile (+ x (* .03 w)) y (* .94 w) h 2 (if current? paint (mix surface paint .74)))]
      [(waterfall)
       (let ([color (if (negative? (cadddr p)) down paint)])
         (tile x y w h 3 color)
         (when (positive? (observation-index d))
           (let* ([a (yy (caddr p))] [offset (* w .35)])
             (stroke (if rtl? (+ right offset) (- x offset)) a (if rtl? right x) a
                     (colors-muted (scene-style sc))))))]))
  (define (display-reading sc d width)
    ;; Retain the full spoken description even when the visible label must
    ;; fit a phone. Prefer meaningful endpoints to an ellipsis mid-number.
    (if (or (not d) (>= width 445) (eq? 'shared (setting (scene-opts sc) 'tooltip #f)))
        (describe sc d)
        (let ([p (observation-point d)])
          (case (kind-of d)
            [(box-plot)
             (format "~a   ~a–~a   Median ~a" (label-for sc d)
               (tick-text (caddr p)) (tick-text (list-ref p 6)) (tick-text (cadr p)))]
            [(histogram)
             (format "~a–~a   ~a ~a" (tick-text (caddr p)) (tick-text (cadddr p))
               (cadr p) (data-name d))]
            [(ohlc candlesticks)
             (format "~a   O~a H~a L~a C~a" (label-for sc d) (tick-text (caddr p))
               (tick-text (list-ref p 3)) (tick-text (list-ref p 4)) (tick-text (cadr p)))]
            [else (describe sc d)]))))
  ;; Keep presentation tracks outside the immutable chart and its snapshots.
  ;; Reconciliation retains node IDs. Sweep departed IDs when the mount changes.
  (define hover-trees (make-thread-parameter #f))
  (define (hover-state tree node)
    (unless (hover-trees) (hover-trees (make-ephemeron-eq-hashtable)))
    (let* ([cache (hover-trees)] [nodes (view/nodes tree)]
           [bucket (or (hashtable-ref cache tree #f)
                       (let ([v (cons nodes (make-eqv-hashtable))])
                         (hashtable-set! cache tree v) v))]
           [states (cdr bucket)] [id (view/node-id node)])
      (unless (eq? nodes (car bucket))
        (set-car! bucket nodes)
        (let ([alive (make-eqv-hashtable)])
          (for-each (lambda (n) (hashtable-set! alive (view/node-id n) #t)) nodes)
          (vector-for-each (lambda (i)
            (unless (hashtable-contains? alive i) (hashtable-delete! states i)))
            (hashtable-keys states))))
      (or (hashtable-ref states id #f)
          (let ([v (vector 'initial '() '() #f)])
            (hashtable-set! states id v) v))))
  (define (blend-levels previous key target t)
    (define old (and key (assoc key previous)))
    (let ([fading (filter-map-levels previous key (- 1 t))])
      (if key (cons (cons key (+ (* target t) (* (- 1 t) (if old (cdr old) 0)))) fading)
          fading)))
  (define (filter-map-levels levels key factor)
    (let loop ([ls levels] [n 0])
      (cond [(or (null? ls) (>= n 12)) '()]
            [(or (equal? key (caar ls)) (< (* factor (cdar ls)) .002))
             (loop (cdr ls) n)]
            [else (cons (cons (caar ls) (* factor (cdar ls))) (loop (cdr ls) (+ n 1)))])))
  (define (hover-levels state key target spec clock)
    (define goal (cons key target))
    (define (settle!)
      (let ([end (if key (list goal) '())])
        (vector-set! state 0 goal)
        (vector-set! state 1 '())
        (vector-set! state 2 end)
        (vector-set! state 3 #f)
        end))
    (cond
      [(or (not spec) (zero? (car spec)) (eq? (vector-ref state 0) 'initial)) (settle!)]
      [else
       (unless (equal? goal (vector-ref state 0))
         (vector-set! state 0 goal)
         (vector-set! state 1 (vector-ref state 2))
         (vector-set! state 3 (gensym "hover")))
       (let* ([id (vector-ref state 3)] [time (and id (clock id))])
         (cond [(not id) (vector-ref state 2)]
               [(or (not time) (>= time (car spec))) (settle!)]
               [else
                (let* ([p (clamp (/ time (car spec)) 0 1)]
                       [t (case (cdr spec)
                            [(ease-in) (* p p)]
                            [(ease-out) (- 1 (* (- 1 p) (- 1 p)))]
                            [(ease-in-out) (* p p (- 3 (* 2 p)))]
                            [else p])]
                       [levels (blend-levels (vector-ref state 1) key target t)])
                  (vector-set! state 2 levels)
                  levels)]))]))
  (define (highlight-key d) (cons (data-name d) (observation-index d)))
  (define (draw-scene sc tree node w h selected)
    (define style (scene-style sc))
    (define ink (colors-ink style))
    (define surface (colors-surface style))
    (define pointer (and tree (view/local-pointer tree node)))
    (define preview (and pointer (hit sc node w h (car pointer) (cadr pointer))))
    (define active (or preview selected))
    (define opts (scene-opts sc))
    (define (responsive? d) (and d (memq (kind-of d) '(bar pie doughnut polar))))
    (define key (and (responsive? active) (or preview (setting opts 'selection #f))
                     (highlight-key active)))
    (define levels
      (cond [(not tree) (if key (list (cons key .6)) '())]
            [(exists (lambda (s) (memq (layer-spec-kind s) '(bar pie doughnut polar))) (scene-layers sc))
             (hover-levels (hover-state tree node) key (if preview 1 .6)
               (and (not (view/reduced-motion? tree))
                    (setting opts 'hover-animation
                      (and (not (eq? (setting opts 'animate #f) 'none)) '(.16 . ease-out))))
               view/animation-time)]
            [else '()]))
    (define (strength d)
      (cond [(and (pair? levels) (assoc (highlight-key d) levels)) => cdr] [else 0]))
    (define name (setting opts 'title (layer-spec-name (car (scene-layers sc)))))
    (define (mark d shape x y r size start end)
      (define s (observation-series d))
      (define custom (series-style s 'renderer #f))
      (define label (series-style s 'data-labels #f))
      (define active? (eq? active d))
      (define i (observation-index d))
      (define cx (if (eq? shape 'rect) (+ x (* .5 r)) x))
      (define cy (if (eq? shape 'rect) (+ y (* .5 size)) y))
      (cond
        [(special? (kind-of d))
         (scoped ([opacity (series-opacity sc node (observation-group d))])
           (draw-range sc d x y r size start end (vector-ref (scene-paints sc) (observation-group d)) active?
                       (eq? (reading-direction node) 'rtl)))]
        [custom
          (scoped ([opacity (series-opacity sc node (observation-group d))])
            (paint-commands style (custom i cx cy active?)))]
        [else (default-mark d shape x y r size start end)])
      (when (and label (vector-ref (scene-visible sc) (observation-group d)))
        (let ([text (label i (data-x d) (data-y d))])
          (when text
            (unless (text? text) (error 'data-labels "expected a string or #f"))
            (center style text cx (max 58 (- cy (if (eq? shape 'rect) 0 (+ 11 r))))
                    12 ink 'medium (min 128 (* w .42)))))))
    (define (default-mark d shape x y r size start end)
      (define paint (vector-ref (scene-paints sc) (observation-group d)))
      (define current? (eq? d active))
      (define alpha (series-opacity sc node (observation-group d)))
      (when (> alpha 0)
        (scoped ([opacity alpha])
          (case shape
            [(sector)
             (let* ([a (strength d)] [edge (+ size (* a (setting opts 'slice-expand 5)))]
                    [outline (setting opts 'slice-outline '(0 . #f))]
                    [width (* a (car outline))]
                    [color (mix paint #xffffff (* a (setting opts 'hover-highlight .18)))])
               ;; Adjacent antialiased edges otherwise leave a hairline of
               ;; background on fractional pixels. Keep exact picking angles.
               (let ([seam (if (and (zero? (setting opts 'slice-gap 0))
                                    (not (eq? (scene-kind sc) 'polar))
                                    (< (- end start) (- (* 2 pi) .001)))
                               (min (/ .6 (max 1 size)) (* .08 (- end start))
                                    (* .25 (- (* 2 pi) (- end start)))) 0)])
                 (paint-sector x y r edge (- start seam) (+ end seam) color))
               (when (> width .01)
                 (draw-arc x y (+ edge (* .5 width)) start end width (or (cdr outline) ink) 'butt)))]
            [(rect)
             (let* ([a (strength d)] [amount (setting opts 'hover-highlight .28)]
                    [guide (setting opts 'bar-indicator '(0 . #f))]
                    [width (min (* a (car guide)) (- (min r size) 6))]
                    [gradient (series-style (observation-series d) 'gradient #f)]
                    [shade (lambda (c) (mix c surface (* amount (- 1 a))))])
               (tile x y (max .8 r) (max .8 size) 5
                     (if gradient
                         (draw-gradient (if (scene-horizontal? sc) 'horizontal 'vertical)
                           (shade (car gradient)) (shade (cdr gradient)))
                         (shade paint)))
               (when (> width .01)
                 (let ([color (or (cdr guide) (mix ink paint .5))])
                   (if (scene-horizontal? sc)
                       (tile (+ x 3) (+ y 3) (- r 6) width (/ width 2) color)
                       (tile (+ x 3) (+ y 3) width (- size 6) (/ width 2) color)))))]
            [else
             (when current? (dot x y (+ r 4) ink) (dot x y (+ r 2.5) surface))
             (if (eq? 'bubble (layer-spec-kind (observation-series d)))
                 (begin (dot x y r paint)
                        (when (> r 2) (dot x y (- r 1.6) (mix surface paint .45))))
                 (let ([shape (car (series-style (observation-series d) 'point-shape '(circle)))])
                   (symbol-at (if (and current? (eq? shape 'none)) 'circle shape) x y r paint)))]))))
    (when (and (> w 0) (> h 0))
      (scoped ([clip (frame-box node w h)])
        (tile 0 0 w h 17 surface)
        (when (and tree (eq? 'focus (view/interaction tree node)))
          (tile 0 0 w h 17 (colors-accent style)) (tile 2 2 (- w 4) (- h 4) 15 surface))
        (cond
          [(or (< w 138) (< h 135))
           (center style (describe sc active) (* .5 w) (* .5 h) 13 ink 'medium w)]
          [else
           (center style name (* .5 w) 17 17 ink 'semibold (- w 14))
           (unless (and active (eq? (setting opts 'tooltip 'nearest) 'none))
             (center style (display-reading sc active w) (* .5 w) 42 14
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
  ;; Preparing once keeps expensive data work out of repeated selection,
  ;; inspection and export calls. The visible stops retain source indices.
  (define (prepare . clauses)
    (if (and (pair? clauses) (scene? (car clauses)) (null? (cdr clauses)))
        (car clauses) (prepare-scene clauses)))
  (define (check-scene sc)
    (unless (scene? sc) (error 'chart "expected a prepared chart")))
  (define (stop sc)
    (let ([v (scene-stops sc)])
      (and (positive? (vector-length v)) (vector-ref v (selected-stop sc)))))
  (define (detail sc d)
    (and d (list (data-name d) (observation-index d) (raw-point d) (describe sc d))))
  (define (inspect-sample sc)
    (check-scene sc)
    (detail sc (stop sc)))
  (define (select-sample sc name index)
    (check-scene sc)
    (let* ([opts (scene-opts sc)] [selection (setting opts 'selection #f)]
           [v (scene-stops sc)])
      (unless (and (text? name) (fixnum? index)
                   (let loop ([i 0])
                     (and (< i (vector-length v))
                          (let ([d (vector-ref v i)])
                            (or (and (string=? name (data-name d)) (= index (observation-index d)))
                                (loop (+ i 1)))))))
        (error 'select-sample "expected a visible name and source index" name index))
      (make-scene
        (cons (list 'selection (string->immutable-string name) index (and selection (caddr selection)))
              (remp (lambda (entry) (eq? (car entry) 'selection)) opts))
        (scene-layers sc) (scene-style sc) (scene-kind sc) (scene-names sc) (scene-paints sc)
        (scene-visible sc) (scene-groups sc) v (scene-xr sc) (scene-yl sc) (scene-yr sc)
        (scene-horizontal? sc) (scene-x-ticks sc) (scene-left-ticks sc) (scene-right-ticks sc))))
  (define (check-extent sc w h direction)
    (check-scene sc)
    (unless (and (finite-number? w) (finite-number? h) (<= 1 w 16384) (<= 1 h 16384)
                 (memq direction '(ltr rtl)))
      (error 'chart "expected positive plot dimensions up to 16384 and ltr or rtl")))
  (define (locate sc width height direction x y)
    (check-extent sc width height direction)
    (unless (and (finite-number? x) (finite-number? y)) (error 'locate "expected local coordinates"))
    (detail sc (hit sc direction width height x y)))
  (define (rows sc)
    (define (fields keys values)
      (map cons keys values))
    (define (extra d)
      (let ([p (observation-point d)])
        (case (kind-of d)
          [(candlesticks ohlc) (fields '("open" "high" "low" "close") (cddr p))]
          [(box-plot) (fields '("min" "q1" "median" "q3" "max") (cddr p))]
          [(waterfall) (fields '("start" "change") (cddr p))]
          [(heatmap) (fields '("value") (cddr p))]
          [else #f])))
    (define (row d)
      (let* ([labels (setting (scene-opts sc) 'labels #f)] [i (observation-index d)]
             [columns (extra d)])
        (cons* (data-name d) i (cond [(eq? (kind-of d) 'heatmap) (label-for sc d)]
                                    [labels (vector-ref labels i)] [else ""])
               (data-x d) (data-y d)
               (if (eq? 'bubble (kind-of d)) (caddr (observation-point d)) "")
               (if columns (list columns) '()))))
    (check-scene sc)
    (apply append
      (map (lambda (s group)
             (if (eq? 'histogram (layer-spec-kind s))
                 (let ([raw (series-style s 'originals #f)])
                   (map (lambda (x i) (list (layer-spec-name s) i "" i x "")) raw (iota (length raw))))
                 (map row group)))
           (scene-layers sc) (scene-groups sc))))
  (define (snapshot sc width height direction)
    (check-extent sc width height direction)
    (unless (and (fixnum? width) (fixnum? height))
      (error 'snapshot "use integer output dimensions"))
    (let ([commands '()])
      (parameterize ([recording (lambda (op) (set! commands (cons op commands)))])
        (draw-scene sc #f direction width height (stop sc)))
      (list width height (reverse commands))))
  (define (chart key . clauses)
    (define sc (apply prepare clauses))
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
      (and d (if (and selection (caddr selection)) ((caddr selection) (data-name d) (observation-index d))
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
    ;; The optional view follows the committed model selection. Hover
    ;; previews stay local to the painter and cannot rebuild a view on paint.
    (define custom (setting opts 'tooltip-view #f))
    (define tip
      (and custom
           (view/size #f 40
             (if current (custom (data-name current) (observation-index current) description)
                 (view/label 'empty-tooltip description)))))
    (define rows (if (eq? 'none (car legend)) '() (legend-rows sc key (caddr legend))))
    (define body (view/size #f (layout/flex 1) plot))
    (define content (if tip (list body tip) (list body)))
    (if (and (null? rows) (not tip)) (view/size #f 264 plot)
        (view/size #f (+ 264 (* 48 (length rows)) (if tip 44 0))
          (apply view/column (format "chart:~s" key) 4 'center
            (if (eq? (car legend) 'top) (append rows content) (append content rows))))))
)
