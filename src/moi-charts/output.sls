(library (moi-charts output)
  (export csv svg png)
  (import (chezscheme) (only (moi canvas) asset-bytes))

  ;; The file API is deliberately side effect free. Let the application
  ;; choose a document picker, private storage or another destination.
  (define (csv rows)
    (define (field v port)
      (cond [(number? v) (display (number->string v) port)]
            [(string? v)
             (write-char #\" port)
             (string-for-each (lambda (c)
                                (when (char=? c #\") (write-char c port))
                                (write-char c port)) v)
             (write-char #\" port)]
            [else (error 'csv "expected strings or numbers")]))
    (define names
      (fold-left
        (lambda (cols row)
          (unless (and (list? row) (memv (length row) '(6 7))) (error 'csv "expected chart rows"))
          (if (null? (list-tail row 6)) cols
              (fold-left
                (lambda (prev pair)
                  (let ([key (car pair)])
                    (unless (member key '("open" "high" "low" "close" "min" "q1" "median" "q3" "max"
                                          "start" "change" "value"))
                      (error 'csv "unknown field" key))
                    (if (member key prev) prev (append prev (list key)))))
                cols (list-ref row 6))))
        '() rows))
    (call-with-string-output-port
      (lambda (port)
        (display "series,index,label,x,y,radius" port)
        (for-each (lambda (name) (write-char #\, port) (display name port)) names)
        (display "\r\n" port)
        (for-each
          (lambda (row)
            (define (more v) (write-char #\, port) (field v port))
            (field (car row) port)
            (for-each more (list-head (cdr row) 5))
            (unless (null? names)
              (let ([extra (if (= (length row) 7) (list-ref row 6) '())])
                (for-each (lambda (name)
                            (more (cond [(assoc name extra) => cdr] [else ""]))) names)))
            (display "\r\n" port))
          rows))))
  (define (xml s)
    (call-with-string-output-port
      (lambda (p)
        (string-for-each
          (lambda (c)
            (case c
              [(#\&) (display "&amp;" p)] [(#\<) (display "&lt;" p)]
              [(#\>) (display "&gt;" p)] [(#\") (display "&quot;" p)]
              [(#\') (display "&apos;" p)]
              [else (let ([v (char->integer c)])
                      (when (or (and (< v 32) (not (memv v '(9 10 13)))) (memv v '(65534 65535)))
                        (error 'svg "invalid XML character" v))
                      (write-char c p))]))
          s))))
  (define (rgb color) (format "#~6,'0x" color))
  (define (coord n)
    (unless (and (real? n) (finite? (inexact n))) (error 'svg "expected finite coordinates"))
    (if (integer? n) (number->string (exact n)) (number->string (inexact n))))
  (define (check frame limit)
    (unless (and (list? frame) (= (length frame) 3)
                 (for-all (lambda (n) (and (fixnum? n) (<= 1 n 16384))) (list-head frame 2))
                 (<= (* (car frame) (cadr frame)) limit) (list? (caddr frame)))
      (error 'output "invalid snapshot or too many pixels" limit)))
  (define svg
    (case-lambda
      [(frame) (write-svg frame '())]
      [(frame family) (write-svg frame (list family))]))
  (define (write-svg frame fonts)
    (check frame (* 16384 16384))
    (unless (or (null? fonts) (and (null? (cdr fonts)) (string? (car fonts))))
      (error 'svg "expected an optional font family"))
    (call-with-string-output-port
      (lambda (p)
        (define id 0)
        (define (uid) (set! id (+ id 1)) id)
        (define (paint c)
          (if (number? c) (rgb c)
              (let ([i (uid)])
                (fprintf p "<defs><linearGradient id=\"g~a\" x2=\"~a\" y2=\"~a\">" i
                         (if (eq? (car c) 'vertical) 0 1) (if (eq? (car c) 'vertical) 1 0))
                (fprintf p "<stop stop-color=\"~a\"/><stop offset=\"1\" stop-color=\"~a\"/></linearGradient></defs>"
                         (rgb (cadr c)) (rgb (caddr c)))
                (format "url(#g~a)" i))))
        (define (rect b r color)
          (apply fprintf p "<rect x=\"~a\" y=\"~a\" width=\"~a\" height=\"~a\" rx=\"~a\" fill=\"~a\"/>"
                 (append (map coord b) (list (coord r) (paint color)))))
        (define (points ps)
          (for-each (lambda (xy) (fprintf p "~a,~a " (coord (car xy)) (coord (cadr xy)))) ps))
        (define (render op)
          (let ([args (cdr op)])
            (case (car op)
              [(clip)
               (let ([i (uid)])
                 (fprintf p "<defs><clipPath id=\"c~a\">" i)
                 (rect (car args) 0 0)
                 (fprintf p "</clipPath></defs><g clip-path=\"url(#c~a)\">" i))]
              [(opacity) (fprintf p "<g opacity=\"~a\">" (coord (car args)))]
              [(end) (display "</g>" p)]
              [(box) (apply rect args)]
              [(path)
               (fprintf p "<~a stroke=\"~a\" stroke-width=\"~a\" fill=\"none\" points=\""
                        (if (cadddr args) "polygon" "polyline") (paint (caddr args)) (coord (cadr args)))
               (points (car args)) (display "\"/>" p)]
              [(fill)
               (fprintf p "<polygon fill=\"~a\" points=\"" (paint (cadr args)))
               (points (car args)) (display "\"/>" p)]
              [(text)
               (apply
                 (lambda (x y size color text weight width)
                   (fprintf p "<text x=\"~a\" y=\"~a\" fill=\"~a\" font-size=\"~a\" font-weight=\"~a\" textLength=\"~a\" lengthAdjust=\"spacingAndGlyphs\">~a</text>"
                     (coord x) (coord y) (rgb color) (coord size)
                     (case weight [(bold) 700] [(semibold) 600] [else 500]) (coord (max 1 (- width (* .3 size)))) (xml text)))
                 args)]
              [else (error 'svg "unexpected command" (car op))])))
        (fprintf p "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~a\" height=\"~a\" viewBox=\"0 0 ~a ~a\" font-family=\"~a\" text-anchor=\"middle\" dominant-baseline=\"central\" stroke-linecap=\"round\" stroke-linejoin=\"round\">"
          (car frame) (cadr frame) (car frame) (cadr frame) (xml (if (null? fonts) "sans-serif" (car fonts))))
        (for-each render (caddr frame))
        (display "</svg>" p))))

  ;; RGBA scanlines in a standard zlib stream with stored DEFLATE blocks.
  ;; Keeping the encoder portable avoids a codec or native plugin dependency.
  (define crc-table
    (vector-map
      (lambda (v)
        (do ([i 0 (+ i 1)] [n v (bitwise-xor (ash n -1) (if (odd? n) #xedb88320 0))])
            ((= i 8) n))) (list->vector (iota 256))))
  (define (put32 port value)
    (let ([b (make-bytevector 4)])
      (bytevector-u32-set! b 0 value (endianness big))
      (put-bytevector port b)))
  (define (chunk port tag data)
    (define crc #xffffffff)
    (define (part b)
      (put-bytevector port b)
      (do ([i 0 (+ i 1)]) ((= i (bytevector-length b)))
        (set! crc (bitwise-xor (ash crc -8)
                    (vector-ref crc-table (bitwise-and 255 (bitwise-xor crc (bytevector-u8-ref b i))))))))
    (put32 port (bytevector-length data))
    (part (string->utf8 tag)) (part data) (put32 port (bitwise-xor crc #xffffffff)))
  (define (encode width height pixels)
    (define (compress p)
      (define a 1) (define b 0)
      (put-u8 p 120) (put-u8 p 1)
      (let loop ([i 0])
        (let* ([n (min 65535 (- (bytevector-length pixels) i))] [end (+ i n)]
               [last (= end (bytevector-length pixels))])
          (put-u8 p (if last 1 0))
          (for-each (lambda (len) (put-u8 p (bitwise-and 255 len)) (put-u8 p (ash len -8)))
                    (list n (- 65535 n)))
          (put-bytevector p pixels i n)
          (do ([j i (+ j 1)]) ((= j end))
            (set! a (mod (+ a (bytevector-u8-ref pixels j)) 65521))
            (set! b (mod (+ a b) 65521)))
          (unless last (loop end))))
      (put32 p (+ (ash b 16) a)))
    (call-with-bytevector-output-port
      (lambda (p)
        (put-bytevector p #vu8(137 80 78 71 13 10 26 10))
        (chunk p "IHDR"
          (call-with-bytevector-output-port
            (lambda (h)
              (put32 h width) (put32 h height)
              (put-bytevector h #vu8(8 6 0 0 0)))))
        (chunk p "IDAT" (call-with-bytevector-output-port compress))
        (chunk p "IEND" #vu8()))))
  ;; The portable font is a mask atlas from Motion's Outfit Medium. Four
  ;; pixels on either side are the screenshot host's transparent padding.
  (define (glyph-index ch)
    (let ([v (char->integer ch)])
      (cond [(<= 32 v 126) (- v 32)] [(<= 160 v 255) (- v 65)]
            [else (case v [(8230) 191] [(8211) 192] [(8212) 193] [(8722) 194]
                          [(8226) 195] [(8217) 196] [(8594) 197] [else 31])])))
  (define (mask atlas text)
    (define offsets (map (lambda (c) (* 1281 (glyph-index c))) (string->list text)))
    (define (advance i) (max 1 (- (bytevector-u8-ref atlas i) 8)))
    (define width (apply + (map advance offsets)))
    (define pixels (make-bytevector (* width 40) 0))
    (let loop ([indices offsets] [x 0])
      (unless (null? indices)
        (let* ([off (car indices)] [n (advance off)])
          (do ([j 0 (+ j 1)]) ((= j 40))
            (bytevector-copy! atlas (+ off 5 (* j 32)) pixels (+ x (* width j)) n))
          (loop (cdr indices) (+ x n)))))
    (list width 40 pixels))
  (define (bounded x) (min 1.0 (max 0.0 x)))
  (define (rounded n) (exact (round n)))
  (define (channel rgb shift) (bitwise-and 255 (ash rgb shift)))
  (define (paint-at paint t)
    (if (fixnum? paint) paint
        (let ([a (cadr paint)] [b (caddr paint)] [t (bounded t)])
          (define (component shift)
            (ash (rounded (+ (* (- 1 t) (channel a shift)) (* t (channel b shift)))) (- shift)))
          (+ (component 0) (component -8) (component -16)))))
  (define png
    (case-lambda
      [(frame) (write-png frame '())]
      [(frame rasterize) (write-png frame (list rasterize))]))
  (define (write-png frame renderers)
    (check frame 2097152)
    (unless (or (null? renderers) (and (null? (cdr renderers)) (procedure? (car renderers))))
      (error 'png "expected an optional glyph renderer"))
    (let* ([w (car frame)] [h (cadr frame)] [pitch (+ (* 4 w) 1)]
           [data (make-bytevector (* pitch h) 0)]
           [x0 0] [y0 0] [x1 w] [y1 h] [opacity 1.0] [stack '()]
           [atlas (and (null? renderers) (asset-bytes "packages/moi-charts/outfit.bin"))])
      (define (save)
        (set! stack (cons (vector x0 y0 x1 y1 opacity) stack)))
      (define (restore)
        (let ([v (car stack)])
          (set! x0 (vector-ref v 0)) (set! y0 (vector-ref v 1))
          (set! x1 (vector-ref v 2)) (set! y1 (vector-ref v 3))
          (set! opacity (vector-ref v 4)) (set! stack (cdr stack))))
      (define (clip x y width height)
        (save)
        (set! x0 (max x0 (rounded x))) (set! y0 (max y0 (rounded y)))
        (set! x1 (min x1 (rounded (+ x width)))) (set! y1 (min y1 (rounded (+ y height)))))
      (define (blend x y paint coverage)
        (let* ([offset (+ 1 (* y pitch) (* x 4))] [alpha (* opacity (bounded coverage))]
               [old (* (- 1 alpha) (/ (bytevector-u8-ref data (+ 3 offset)) 255.0))]
               [total (+ alpha old)])
          (define (component index shift)
            (let ([i (+ offset index)] [value (channel paint shift)])
              (bytevector-u8-set! data i
                (if (zero? old) value
                    (rounded (/ (+ (* alpha value) (* old (bytevector-u8-ref data i))) total))))))
          (when (> alpha 0)
            (component 0 -16) (component 1 -8) (component 2 0)
            (bytevector-u8-set! data (+ 3 offset) (rounded (* 255 total))))))
      (define (span left top right bottom visit)
        (let ([a (max x0 (exact (floor left)))] [b (min x1 (exact (ceiling right)))]
              [c (max y0 (exact (floor top)))] [d (min y1 (exact (ceiling bottom)))])
          (do ([y c (+ 1 y)]) ((>= y d))
            (do ([x a (+ 1 x)]) ((>= x b)) (visit x y)))))
      (define (box coords r paint)
        (let* ([x (car coords)] [y (cadr coords)] [width (caddr coords)] [height (cadddr coords)]
               [right (+ x width)] [bottom (+ y height)]
               [horizontal (and (pair? paint) (eq? 'horizontal (car paint)))])
          (span x y right bottom
            (lambda (i j)
              (let* ([px (+ i .5)] [py (+ j .5)]
                     [dx (+ r (max (- x px) (- px right)))]
                     [dy (+ r (max (- y py) (- py bottom)))]
                     [d (if (or (<= dx 0) (<= dy 0)) (max dx dy)
                            (sqrt (+ (* dx dx) (* dy dy))))])
                (blend i j (if (fixnum? paint) paint
                               (paint-at paint (if horizontal (/ (- px x) width) (/ (- py y) height))))
                       (- (+ r .5) d)))))))
      (define (stroke ps width color closed?)
        (define radius (+ .5 (* width .5)))
        (define (segment a b)
          (let* ([ax (car a)] [ay (cadr a)] [bx (car b)] [by (cadr b)]
                 [dx (- bx ax)] [dy (- by ay)] [norm (+ (* dx dx) (* dy dy))])
            (span (- (min ax bx) radius) (- (min ay by) radius)
                  (+ (max ax bx) radius) (+ (max ay by) radius)
              (lambda (x y)
                (let* ([u (- (+ x .5) ax)] [v (- (+ y .5) ay)]
                       [t (if (zero? norm) 0 (bounded (/ (+ (* u dx) (* v dy)) norm)))]
                       [a (- u (* t dx))] [b (- v (* t dy))])
                  (blend x y color (- radius (sqrt (+ (* a a) (* b b))))))))))
        (let loop ([xs ps])
          (if (pair? (cdr xs)) (begin (segment (car xs) (cadr xs)) (loop (cdr xs)))
              (when closed? (segment (car xs) (car ps))))))
      (define (fill ps paint)
        (let ([top (apply min (map cadr ps))] [bottom (apply max (map cadr ps))])
          ;; Even-odd scan conversion. Half-open edges count a shared vertex once.
          (do ([j (max y0 (exact (floor top))) (+ j 1)]) ((>= j (min bottom y1)))
            (let* ([y (+ .5 j)] [color (paint-at paint (/ (- y top) (max .01 (- bottom top))))]
                   [crossings
                    (let loop ([a (car (last-pair ps))] [xs ps] [out '()])
                      (if (null? xs) (list-sort < out)
                          (let* ([b (car xs)] [ay (cadr a)] [by (cadr b)])
                            (loop b (cdr xs)
                              (if (eq? (< ay y) (< by y)) out
                                  (cons (+ (car a) (* (- (car b) (car a)) (/ (- y ay) (- by ay))))
                                        out))))))])
              (let loop ([xs crossings])
                (unless (null? xs)
                  (let ([a (car xs)] [b (cadr xs)])
                    (span a j b (+ j 1)
                      (lambda (i j) (blend i j color (- (min (+ i 1) b) (max a i))))))
                  (loop (cddr xs))))))))
      (define (label x y size color text weight width)
        (let* ([glyphs (if atlas (mask atlas text) ((car renderers) text size weight))]
               [cols (car glyphs)] [rows (cadr glyphs)] [m (caddr glyphs)]
               [height (if atlas (* size (/ 40.0 24)) rows)]
               [width (if atlas (min width (* cols (/ size 24.0))) (min width cols))]
               [left (- x (* width .5))] [top (- y (* height .5))])
          (define (sample px py)
            (if (and (<= 0 px (- cols 1)) (<= 0 py (- rows 1)))
                (bytevector-u8-ref m (+ px (* py cols))) 0))
          (unless (and (fixnum? cols) (fixnum? rows) (> cols 0) (> rows 0)
                       (= (* rows cols) (bytevector-length m)))
            (error 'png "expected a positive width, height and packed alpha8 mask"))
          (span left top (+ left width) (+ top height)
            (lambda (i j)
              (define (at i j)
                (let* ([u (- (* cols (/ (- (+ i .5) left) width)) .5)]
                     [v (- (* rows (/ (- (+ j .5) top) height)) .5)]
                     [ix (exact (floor u))] [iy (exact (floor v))] [dx (- u ix)] [dy (- v iy)])
                (define (row n) (+ (* (- 1 dx) (sample ix n)) (* dx (sample (+ ix 1) n))))
                  (+ (* (row iy) (- 1 dy)) (* (row (+ 1 iy)) dy))))
              (blend i j color (/ (+ (at (- i .25) (- j .25)) (at (+ i .25) (- j .25))
                                      (at (- i .25) (+ j .25)) (at (+ i .25) (+ j .25))) 1020.0))))))
      (when (and atlas (not (= 253638 (bytevector-length atlas))))
        (error 'png "unexpected Outfit mask atlas"))
      (for-each
        (lambda (command)
          (let ([a (cdr command)])
            (case (car command)
              [(clip) (apply clip (car a))]
              [(opacity) (save) (set! opacity (* opacity (bounded (car a))))]
              [(end) (restore)]
              [(path) (apply stroke a)]
              [(box) (apply box a)]
              [(fill) (apply fill a)]
              [(text) (apply label a)]
              [else (error 'png "unexpected command" (car command))])))
        (caddr frame))
      (encode w h data)))
)
