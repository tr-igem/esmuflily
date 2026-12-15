%% Esmuflily - Support for SMuFL/Ekmelos
%% Copyright (c) 2020-2026 Thomas Richter
%%
%% Permission is hereby granted, free of charge, to any person obtaining a copy
%% of this software and associated documentation files (the "Software"), to deal
%% in the Software without restriction, including without limitation the rights
%% to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
%% copies of the Software, and to permit persons to whom the Software is
%% furnished to do so, subject to the following conditions:
%%
%% The above copyright notice and this permission notice shall be included in all
%% copies or substantial portions of the Software.
%%
%% THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
%% IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
%% FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
%% AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
%% LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
%% OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
%% SOFTWARE.
%%
%%
%% File: esmufl.ily
%%
%%

\version "2.24.0"

%% let-values
#(use-modules (srfi srfi-11))

#(load "ekmd.scm")


%% Font

#(define ekm:font-name #f)
#(define ekm:font-size 5)
#(define ekm:draw-paths #f)


%% Predicates

#(define (number-or-list? x)
  (or (number? x) (list? x)))

#(define ekm-cp? integer?)

#(define (ekm-cdr-cp? x)
  (or (null? (cdr x))
      (and (ekm-cp? (cadr x)) (< 31 (cadr x)))))

#(define (ekm-cp-or-string? x)
  (or (ekm-cp? x) (string? x)))

#(define (ekm-cp-or-vector? x)
  (or (ekm-cp? x) (vector? x)))

#(define (ekm-extext? x)
  (or (not x)
      (ekm-cp? x)
      (string? x)
      (pair? x)))

#(define (ekm-type? x)
  (or (symbol? x) (pair? x)))

#(define (ekm-draw? x)
  (and (pair? x) (eq? 'draw (car x))))


%% SMuFL mode

#(define (ekm? grob)
  (eq? 'ekm (ly:grob-property grob 'font-series #f)))

#(define (ekm-mode grob)
  (ly:grob-property grob 'font-series 'default))

ekmOn =
#(define-music-function (name sil) (symbol? scheme?)
  #{
    \override #`(,name font-series) = #'ekm
    \override #`(,name stencil) = #sil
  #})

ekmOff =
#(define-music-function (name) (symbol?)
  #{
    \revert #`(,name font-series)
    \revert #`(,name stencil)
  #})


%% Markup and stencils

#(define-markup-command (ekm-str layout props str)
  (string?)
  #:properties ((font-size 0)
                (font-name ekm:font-name))
  (interpret-markup
    layout
    (cons
      `((font-size . ,(+ ekm:font-size font-size))
        (font-name . ,font-name))
      props)
    str))

#(define-markup-command (ekm-char layout props cp)
  (ekm-cp?)
  #:properties ((font-size 0)
                (font-name ekm:font-name))
  (if (zero? cp)
    point-stencil
  (if ekm:draw-paths
    (ekm-path-stencil cp font-size 0 #t)
    (interpret-markup layout
      (cons
        `((font-size . ,(+ ekm:font-size font-size))
          (font-name . ,font-name))
        props)
      (ly:wide-char->utf-8 cp)))))

#(define-markup-command (ekm-charf layout props cp ff)
  (ekm-cp? number-or-list?)
  #:properties ((font-size 0)
                (font-name ekm:font-name))
  (let ((f (if (pair? ff) (car ff) ff)))
    (if (and (number? f) (negative? f))
      (if (defined? 'ekm-path-stencil)
        (ekm-path-stencil cp font-size (if (= -1 f) 0 (- f)) (= -1 f))
        empty-stencil)
      (interpret-markup layout
        (cons
          (cons*
            `(font-size . ,(+ ekm:font-size font-size))
            `(font-name . ,font-name)
            (if (null? ff)
              ff
              `((font-features .
                ,(if (number? f)
                  (list (string-append "salt " (number->string f)))
                  ff)))))
          props)
        (ly:wide-char->utf-8 cp)))))

#(define-markup-command (ekm-chars layout props cps)
  (cheap-list?)
  #:properties ((font-size 0))
  (if (null? cps)
    point-stencil
  (if ekm:draw-paths
    (stack-stencil-line 0
      (map (lambda (cp) (ekm-path-stencil cp font-size 0 #t)) cps))
    (interpret-markup layout props
      (make-ekm-str-markup (apply string (map integer->char cps)))))))

#(define-markup-command (ekm-text layout props txt)
  (ekm-extext?)
  (if (not txt)
    empty-stencil
    (interpret-markup layout props
      (if (ekm-cp? txt)
        (make-ekm-char-markup txt)
      (if (pair? txt)
        (if (ekm-cp? (car txt))
          (if (ekm-cdr-cp? txt)
            (make-ekm-chars-markup txt)
            (make-ekm-charf-markup (car txt) (cdr txt)))
          txt)
        txt)))))

#(define-markup-command (ekm-wrap layout props text)
  (ekm-extext?)
  empty-stencil)

#(define ekm:lily-style `(
  (default . ,make-simple-markup)
  (sans . ,make-sans-markup)
  (serif . ,(if (ly:version? < '(2 25)) make-roman-markup make-serif-markup))
  (typewriter . ,make-typewriter-markup)))

#(define-markup-command (ekm-lily layout props style txt)
  (symbol? ekm-extext?)
  (if (not txt)
    empty-stencil
    (interpret-markup layout
     (cons '((font-series . ())) props)
     ((or (assq-ref ekm:lily-style style) make-simple-markup)
      (if (ekm-cp? txt)
        (if (zero? txt) point-stencil (ly:wide-char->utf-8 txt))
      (if (pair? txt)
        (if (ekm-cp? (car txt))
          (if (ekm-cdr-cp? txt)
            (apply string (map integer->char txt))
            (make-override-markup
             `(font-features .
               ,(if (number? (cadr txt))
                  (list (format #f "salt ~a" (cadr txt)))
                  (cdr txt)))
              (ly:wide-char->utf-8 (car txt))))
          txt)
        txt))))))

#(define-markup-command (ekm-concat layout props args)
  (cheap-list?)
  (stack-stencil-line 0
    (interpret-markup-list layout props
      (map make-ekm-text-markup args))))

#(define-markup-command (ekm-line layout props args)
  (cheap-list?)
  #:properties ((word-space)
                (text-direction RIGHT))
  (let ((sil (interpret-markup-list layout props
          (map (lambda (s)
           (if (or (ekm-cp? s) (pair? s))
             (make-general-align-markup Y DOWN (make-ekm-text-markup s))
             s))
           args))))
    (stack-stencil-line word-space
      (if (= LEFT text-direction) (reverse sil) sil))))

#(define-markup-command (ekm-join-line layout props sep args)
  (markup? markup-list?)
  #:properties ((word-space)
                (text-direction RIGHT))
  (let ((s (interpret-markup layout props sep))
        (ls (interpret-markup-list layout props args)))
    (let join ((l (cdr ls)) (r (list (car ls))))
      (if (null? l)
        (stack-stencil-line word-space
          (if (= LEFT text-direction) r (reverse r)))
        (join (cdr l) (cons* (car l) s r))))))

#(define (ekm:char layout props cp)
  (interpret-markup layout props (make-ekm-char-markup cp)))

#(define (ekm:text layout props txt)
  (interpret-markup layout props (make-ekm-text-markup txt)))

#(define (ekm:kern pad . sil)
  (fold (lambda (s r)
    (let ((dist (ly:skyline-distance
            (cdr (ly:skylines-for-stencil r Y))
            (car (ly:skylines-for-stencil s Y))
            pad)))
     (ly:stencil-add
      r
      (ly:stencil-translate-axis s
        (cond
         ((or (inf? dist) (negative? dist)) pad)
         ((< (- dist (ekm-extent r X)) pad) (+ dist pad))
         (else dist))
        X))))
    (car sil)
    (cdr sil)))

#(define (ekm:identity x y) y)


#(define-public CX #b101)
#(define-public CY #b110)
#(define-public CXY #b111)
#(define-public STEMCX #b001)
#(define-public STEMCXY #b011)

#(define (ekm-center center sil)
  (let ((s (if (logtest center 1) (ly:stencil-aligned-to sil X CENTER) sil)))
    (if (logtest center 2) (ly:stencil-aligned-to s Y CENTER) s)))

#(define-markup-command (ekm-cchar layout props center cp)
  (integer? ekm-cp?)
  (ekm-center center (ekm:char layout props cp)))

#(define (ekm-cchar grob center cp)
  (ekm-center center
    (grob-interpret-markup grob
      (make-ekm-char-markup cp))))

#(define (ekm-ctext grob center txt)
  (ekm-center center
    (grob-interpret-markup grob
      (make-ekm-text-markup txt))))

#(define-markup-command (ekm-ctext layout props center txt)
  (integer? ekm-extext?)
  (ekm-center
    (if (> center 3)
      center
      (logand center
        (if (ekm-cp? txt) 0
        (if (pair? txt)
          (if (ekm-cp? (car txt)) (if (ekm-cdr-cp? txt) 1 0) 3) 3))))
    (interpret-markup layout props
      (make-ekm-text-markup txt))))

#(define-markup-command (ekm-combine layout props cp x y scp)
  (ekm-cp? number? number? ekm-cp?)
  (interpret-markup layout props
    (markup #:combine
      #:ekm-char cp
      #:translate-scaled (cons x y) #:ekm-char scp)))


#(define (ekm-extent sil dir)
  (interval-length (ly:stencil-extent sil dir)))

#(define (ekm-bound iv dir)
  (if (negative? dir) (car iv)
  (if (zero? dir) (interval-center iv)
  (cdr iv))))

#(define (ekm-dim grob mk dir)
  (cdr (ly:stencil-extent (grob-interpret-markup grob mk) dir)))

#(define (ekm-dir stem)
  (let ((dir (if (null? (ly:grob-object stem 'beam))
              (ly:grob-property stem 'direction)
              (ly:grob-property-data stem 'direction))))
    (if (number? dir) dir UP)))

#(define-markup-command (ekm-hspace layout props x)
  (number?)
  #:properties ((font-size 0))
  (ly:make-stencil "" (cons 0 (* x (magstep font-size))) empty-interval))


%% Table access

#(define MAIN -1)

#(define (ekm:mv f) (if f 1 MAIN))

#(define (ekm:reverse dir)
  (and dir (if (negative? dir) UP DOWN)))

#(define (ekm:sym val dir)
  (if (or (not dir) (not-pair? val))
    val
    (if (or (null? (cdr val)) (negative? dir)) (car val) (cdr val))))

#(define (ekm:symbol val dir)
  (if (or (not dir) (not-pair? val) (markup-function? (car val)))
    val
    (if (or (null? (cdr val)) (negative? dir)) (car val) (cdr val))))

#(define (ekm:assq tab key)
  (or (assq-ref tab key) (cdar tab)))

#(define (ekm:asstl type style)
  (ekm:assq (assq-ref ekm:types type) style))

#(define* (ekm:assid type key #:optional (dir #f))
  (let ((t (cdar (assq-ref ekm:types type))))
    (if key (ekm:sym (assoc-ref t key) dir)
    (if (eq? #t (car t)) (cdr t) t))))

#(define (ekm:asst tab style key dir)
  (let ((stab (if style (ekm:assq (if (symbol? tab) (assq-ref ekm:types tab) tab) style) tab)))
    (ekm:sym
      ;; key #f never occurs
      ;(if key (or (assoc-ref stab key) (cdr (last stab))) stab)
      (or (assoc-ref stab key) (cdr (last stab)))
      dir)))

#(define (ekm:assld tab grob log dir)
  (ekm:asst tab
    (if (ly:grob? grob) (ly:grob-property grob 'style) grob)
    (or log (ly:grob-property grob 'duration-log))
    (or dir (ekm-dir (ly:grob-object grob 'stem)))))

#(define (ekm:asslim type style size dir)
  (let ((e (let sel ((t (ekm:asstl type style)))
              (if (null? t) 0
              (if (<= size (caar t)) (cdar t)
              (sel (cdr t)))))))
    (ekm:sym e dir)))


%% Token table

#(define (ekm:asstk tab def)
  (if (null? tab) #f
  (if (string-prefix? (caar tab) def) (car tab)
  (ekm:asstk (cdr tab) def))))

#(define ekm:num (string->char-set "0123456789/"))

#(define (ekm:tokens type style dir tokens def)
 (let ((tab (if (symbol? type) (ekm:assid type #f) type)))
  (let cvt ((k '()) (v '()) (d def))
    (if (string-null? d)
      (if tokens (cons* (reverse k) (reverse v)) (reverse v))
      (let ((f (or (ekm:asstk tab d)
                   (ekm:asstk ekm-shared-tab d)
                   (let ((i (string-skip d ekm:num)))
                    (if i (if (= 0 i) #f i) (string-length d))))))
        (cond
         ((not f)
          (ly:warning "Definition string has unknown characters `~a'" d)
          (cvt k v ""))
         ((pair? f)
          (cvt
           (if (and tokens (cdr f)) (cons* (car f) k) k)
           (cons* (make-ekm-text-markup (ekm:symbol (cdr f) dir)) v)
           (substring d (string-length (car f)))))
         (else
          (cvt
           k
           (cons* (make-ekm-number-markup style (substring d 0 f)) v)
           (substring d f)))))))))

#(define (ekm:def-prefix def)
  (let ((pfx (and (not (string-null? def)) (eqv? #\* (string-ref def 0)))))
   (cons pfx (if pfx (string-drop def 1) def))))

#(define-markup-command (ekm-def layout props type def)
  (ekm-type? string?)
  #:properties ((number-style #f))
  (stack-stencil-line 0
   (interpret-markup-list layout props
    (ekm:tokens
     type
     (cond
      ((symbol? number-style) number-style)
      ((symbol? type) type)
      (else 'default))
     #f #f def))))


%% Number

#(define-markup-command (ekm-number layout props style arg)
  (symbol? number-or-string?)
  #:properties
   ((font-size 0)
    (mixed #t)
    (fraction-style 'default)
    (fraction-size -6)
    (fraction-align -1)
    (bar-thickness 0.15)
    (x-padding 0.2)
    (xy-padding 0.1)
    (y-padding 0.1)
    (word-space)
    (fall-back-style '()))

  (define (integer num dir frac)
    (ly:stencil-aligned-to
     (interpret-markup layout props
      (make-fontsize-markup
       (if frac fraction-size 0)
       (let ((tab (ekm:asstl 'number style)))
        (cond
         ((pair? tab)
          (let ((sym (assv-ref tab num)))
           (if sym
            (make-ekm-text-markup sym)
            (let* ((sym (assv-ref tab 'ekm))
                   (style (if (symbol? fall-back-style) fall-back-style (car sym))))
             ((cdr sym) (make-override-markup '(fall-back-style . ())
                         (make-ekm-number-markup style num)))))))
         ((procedure? tab)
          (tab style (number->string num 10)))
         (else
          (let digit ((f (not num)) (n num) (l '()))
           (if f
            (make-ekm-concat-markup l)
            (digit
              (< n 10)
              (quotient n 10)
              (cons* ((if (vector? tab) vector-ref +) tab (remainder n 10)) l)))))))))
     Y dir))

  (define (bar l b r t)
    (make-line-stencil
     (* bar-thickness (magstep (+ font-size fraction-size)))
     l b r t))

  (define (align center sil)
    (cond
     ((or center (= CENTER fraction-align))
      (ly:stencil-translate-axis
        (ly:stencil-aligned-to sil Y CENTER)
        (* 0.5 (ekm-extent (integer 0 DOWN #f) Y)) Y))
     ((< 0 fraction-align)
      (ly:stencil-translate-axis
        (ly:stencil-aligned-to sil Y UP)
         fraction-align Y))
     (else
      (ly:stencil-aligned-to sil Y fraction-align))))

  (define (fraction num small line slash)
    (let* ((mag (magstep font-size))
           (pre (and small slash (assv-ref (ekm:asstl 'fraction style) num)))
           (n (or pre (integer (numerator num) DOWN #t)))
           (d (or pre (integer (denominator num) (if line DOWN UP) #t)))
           (b (or pre (ekm:asstl 'sign style))))
     (align #f
      (cond
       (line
        (ekm:kern (* x-padding mag)
         n
         (ly:stencil-aligned-to
           (if (first b)
             (interpret-markup layout props
              (make-fontsize-markup fraction-size
               (make-ekm-text-markup (first b))))
             (bar 0 0 (* 0.6 (ekm-extent n X)) (* 0.95 (ekm-extent n Y))))
           Y DOWN)
         d))
       (slash
        (if pre
          (ekm:text layout props pre)
          (let ((sym (if small (second b) (third b))))
            (ekm:kern (* xy-padding mag)
             n
             (ly:stencil-aligned-to
              (if sym
                (ekm:text layout props sym)
                (let ((h (* 0.6 (ekm-extent n Y))))
                  (bar (- h) (- h) h h)))
              Y CENTER)
             d))))
       (else ; vertical
        (let* ((n (ly:stencil-aligned-to n X CENTER))
               (d (ly:stencil-aligned-to d X CENTER)))
         (stack-stencils Y DOWN
           (* y-padding mag)
           (if (eq? 'none fraction-style)
             (list n d) ; no bar
             (let ((w (interval-union (ly:stencil-extent n X) (ly:stencil-extent d X))))
              (list n (bar (car w) 0 (cdr w) 0) d))))))))))

  (let* ((num (if (string? arg) (string->number arg 10) arg))
         (n (truncate num))
         (small (< fraction-size 0))
         (line (memq fraction-style '(horizontal line)))
         (slash (memq fraction-style '(diagonal slash))))
    (cond
     ((or (integer? num) (inexact? num))
      (integer n DOWN #f))
     ((and mixed (positive? n))
      (stack-stencil-line
        (if (and line (not small)) (* word-space (magstep font-size)) 0)
        (list
          (integer n DOWN #f)
          (if (eq? 'plus mixed)
            (align #t
              (ekm:text layout props (fourth (ekm:asstl 'sign style))))
            empty-stencil)
          (fraction (- num n) small line slash))))
     (else
      (fraction num small line slash)))))


%% Metadata access

#(define (ekm:md key)
  (assq-ref ekmd:defaults key))

#(define (ekm:md-glyph grob key)
  (let* ((cp (if (pair? key) (car key) key))
         (d (assv-ref ekmd:glyphs cp)))
    (if d
      (if (first d)
        d
        (let* ((sil
                (if (ly:grob? grob)
                  (begin
                    (ly:grob-set-property! grob 'font-size 0)
                    (grob-interpret-markup grob (make-ekm-char-markup cp)))
                  grob))
               (w (* 0.5 (ekm-extent sil X)))
               (h (ly:stencil-extent sil Y))
               (c (list #t
                   (cons (1- (/ (car (second d)) w))
                         (/ (cdr (second d)) (abs (cdr h))))
                   (cons (1- (/ (car (third d)) w))
                         (/ (cdr (third d)) (abs (car h)))))))
         (assv-set! ekmd:glyphs cp c)
         c))
      '(#t (-1 . 0) (1 . 0)))))


%% Segment bar

#(define-markup-command (ekm-segment-bar layout props sym len axis)
  (pair? number? integer?)
  #:properties
   ((font-size 0)
    (bar-padding -0.08))

  (define (extent sil x dir)
    (if x (ekm-extent sil X)
          (abs (interval-bound (ly:stencil-extent sil Y) dir))))

  (define (orient proc h v x)
    (if x (proc h v) (proc v h)))

  (define (scale sil f x)
    (if x (ly:stencil-scale sil f 1) (ly:stencil-scale sil 1 f)))

  (define (translate sil ofs x)
    (ly:stencil-translate sil (if x (cons ofs 0) (cons 0 ofs))))

  (let* ((x (eqv? X axis))
         (lbar (ekm:text layout props (ekm:sym (cdr sym) LEFT)))
         (rbar (ekm:text layout props (ekm:sym (cdr sym) RIGHT)))
         (lext (extent lbar x UP))
         (rext (extent rbar x DOWN))
         (dist (- len lext rext (* 2 bar-padding)))
         (thickness
          (and
           (pair? (car sym)) (eq? 'draw (caar sym))
           (cond
            ((symbol? (cdar sym))
              (symmetric-interval
                (* 0.5 (magstep font-size) (ekm:md (cdar sym)))))
            ((number-pair? (cdar sym))
              (cdar sym))
            (else
              (ly:stencil-extent
                (ekm:text layout props (cdar sym))
                (other-axis axis))))))
         (bar
          (cond
           ((< dist (abs (* 2 bar-padding)))
            empty-stencil)
           (thickness
            (orient make-filled-box-stencil (cons 0 dist) thickness x))
           (else
            (let* ((sil (ekm:text layout props (car sym)))
                   (sil (if x sil (ly:stencil-aligned-to sil Y DOWN)))
                   (size (+ (extent sil x UP) bar-padding))
                   (cnt (inexact->exact (truncate (/ dist size)))))
             (if (zero? cnt)
              (scale sil (/ dist size) x)
              (stack-stencils axis RIGHT bar-padding
               (make-list cnt (scale sil (/ dist cnt size) x)))))))))
    (ly:stencil-add
      (translate (if x (ly:stencil-aligned-to rbar X RIGHT) rbar) len x)
      (translate bar (+ lext bar-padding) x)
      lbar)))


%% Orientation

#(define-public N 2)
#(define-public NE 1.5)
#(define-public E 1)
#(define-public SE 0.5)
#(define-public S 0)
#(define-public SW -0.5)
#(define-public W -1)
#(define-public NW -1.5)
#(define-public NS -2)
#(define-public NESW -2.5)
#(define-public EW -3)
#(define-public SENW -3.5)

#(define (ekm:orient-trans angle sil)
  (case angle
    ((0 1) (flip-stencil angle sil))
    (else (ly:stencil-rotate sil angle 0 0))))

#(define-markup-command (ekm-orient layout props type style orient)
  (symbol? symbol? number?)
  (let* ((val (ekm:asstl type style))
         (len (if (vector? val) (vector-length val) 0))
         (tmap (ekm:asstl type 'ekm))
         (imap (assv-ref tmap len))
         (tmap (assv-ref tmap -1))
         (idx (max 0 (min (1- (vector-length tmap))
                (- 4 (inexact->exact (ceiling (* orient 2))))))))
    (let fnd ((i idx))
      (let* ((j (if imap (list-index (lambda (e) (= e i)) imap) i))
             (sym (and j (if (= 0 len) (+ val j)
                         (if (< j len) (vector-ref val j) #f)))))
        (if sym
          (interpret-markup layout props (make-ekm-text-markup sym))
          (let ((t (vector-ref tmap i)))
            (if (pair? t)
              (ekm:orient-trans (cdr t) (fnd (car t)))
              (fnd t))))))))

#(define ekm-orient-pos '#(
  (0 . 1)
  (1 . 1)
  (1 . 0.5)
  (1 . 0)
  (0 . -1)
  (-1 . 0)
  (-1 . 0.5)
  (-1 . 1)))

#(define-markup-command (ekm-label layout props orient label arg)
  (boolean-or-number? markup? markup?)
  #:properties ((font-size 0)
                (label-size -4)
                (padding 0.3))
  (let ((pos (if (number? orient)
              (vector-ref ekm-orient-pos
                (max 0 (min 7 (- 4 (inexact->exact (ceiling (* orient 2)))))))
              #f)))
    (if pos
      (let* ((lbl (interpret-markup layout
                    (cons `((font-size . ,(+ font-size label-size))) props)
                    label))
             (sil (interpret-markup layout props arg)))
        (if (= 0 (car pos))
          (ly:stencil-combine-at-edge
            (ekm-center 1 sil) Y (cdr pos) (ekm-center 1 lbl) padding)
          (ly:stencil-combine-at-edge
            sil
            X (car pos)
            (if (= 0 (cdr pos))
              lbl
              (ly:stencil-translate lbl
                (cons 0 (* (- (ekm-extent sil Y) (ekm-extent lbl Y)) (cdr pos)))))
            padding)))
      sil)))


%% Standard staff line position

#(define ekm-linepos-tab '(
  (5 4 2 0 -2 -4)
  (2 1 -1)
  (1 0)
))

#(define (ekm-linepos lines)
  (or (assv-ref ekm-linepos-tab lines)
      (let ((lp (iota lines (1- lines) -2)))
        (set! ekm-linepos-tab (acons lines lp ekm-linepos-tab))
        lp)))


%% Clef

#(define (ekm-init-clef tab)
  (let init ((t (or tab (ekm:assid 'clef #f))))
    (if (null? t) #t
    (let ((sym (ekm:sym (cdar t) MAIN)))
      (if (not (or (string-prefix? "clefs." (caar t))
                   (string-prefix? "_" (caar t))))
        (if (or (not-pair? sym) (null? (cdr sym)) (pair? (second sym)))
          (add-new-clef (caar t) (caar t) 0 0 0)
          (add-new-clef (caar t) (caar t) (second sym) (third sym) (fourth sym))))
      (init (cdr t))))))

#(define ekm:clef-on #f)

#(define-public ekm:clef-change-font-size '(1.5 . -2))
#(define-public ekm:clef-modifier-font-size 4)

#(define (ekm-clef-offset name dir)
  (let ((sym (ekm:assid 'clef name MAIN)))
   (ekm:sym
    (if (pair? sym)
     ((if (pair? (second sym)) cdr cddddr) sym)
     `((,CENTER ,(- dir) 0 0)))
    dir)))

#(define-markup-command (ekm-clef-modifier layout props trans style)
  (number-or-string? symbol?)
  (let ((num (make-ekm-number-markup 'clef-modifier trans)))
   (interpret-markup layout props
    (if (eq? 'default style)
     num
     (make-ekm-with-parens-markup 'clef-modifier style num)))))

#(define-markup-command (ekm-clef layout props name mode)
  (string? symbol?)
  #:properties
   ((font-size 0)
    (Y-offset 0)
    (x-padding 0.8))

  (define (draw name change sil)
    (let* ((val (ekm:assid 'clef name))
           (sym (ekm:sym val (ekm:mv change)))
           (mk (ekm:sym (or sym (ekm:sym val MAIN)) MAIN))
           (mk (and mk (make-ekm-text-markup mk))))
      (if mk
       (interpret-markup layout props
        (if (eq? #t change)
         (make-fontsize-markup
          (if (pair? sym)
           (second sym)
           ((if sym car cdr) ekm:clef-change-font-size))
          mk)
         mk))
       (and sil empty-stencil))))

  (let* ((name (string-split name #\_))
         (len (length name))
         (trans (or (and (> len 2) (string->number (second name) 10)) 0))
         (dir (sign trans))
         (style (if (< len 3) 'default (string->symbol (third name))))
         (attr (if (< len 4) #f (string->symbol (fourth name))))
         (change (string=? "change" (last name)))
         (name (first name))
         (fmt "_~a_~d_~a"))
   (cond
    ((eq? 'arrow attr)
     (draw (format #f fmt name dir attr) change #t))
    ((eq? 'schaeffer mode)
     (let* ((fname (format #f fmt name 0 mode))
            (clef (draw fname #f #t)))
      (if (and (or change (eq? 'on attr)) (not (eq? 'off attr)))
        (ly:stencil-add
         clef
         (ly:stencil-translate
          (draw fname 'on #t)
          (cons (- (ekm-extent clef X))
                (if (string=? "clefs.G" name) 2 -2))))
        clef)))
    ((or (zero? trans) (eq? 'default mode))
     (draw name change #t))
    ((eq? 'sorabji mode)
     (let* ((clef
             (and (or (not change) (eq? 'on attr))
                  (not (eq? 'off attr))
                  (draw name change #f)))
            (modifier
             (ly:stencil-translate
              (draw (format #f fmt "" trans mode) #f #t)
              (cons 0 (- Y-offset)))))
      (if clef
        (ly:stencil-combine-at-edge
         clef X RIGHT modifier
         (* x-padding (magstep font-size)))
        modifier)))
    (else
     (or
      (draw (format #f fmt name trans
              (if (eq? 'liga mode) style (format #f "~a_~a" style mode)))
            change #f)
      (let* ((fname (format #f fmt name dir mode))
             (clef (draw fname change #f))
             (name (if clef fname name))
             (clef (or clef (draw name change #t))))
       (if clef
         (let* ((offset (ekm-clef-offset name dir))
                (modifier
                 (make-ekm-clef-modifier-markup (abs trans) style))
                (modifier
                 (interpret-markup layout props
                  (make-fontsize-markup
                   (if change (cdr ekm:clef-change-font-size) 0)
                   modifier)))
                (xext (ly:stencil-extent clef X))
                (yext (ly:stencil-extent clef Y)))
          (ly:stencil-add
           clef
           (ly:stencil-translate
            (ly:stencil-aligned-to (ly:stencil-aligned-to
             modifier X (first offset)) Y (second offset))
            (cons
             (+ (interval-center xext)
                (* 0.5 (interval-length xext) (third offset)))
             (+ (interval-bound yext dir)
                (* 0.5 (interval-length yext) (fourth offset)))))))
         empty-stencil)))))))

#(define (ekm-clef grob)
  (grob-interpret-markup grob
   (make-override-markup
    `(Y-offset . ,(ly:grob-property grob 'Y-offset))
     (make-ekm-clef-markup
      (ly:grob-property grob 'glyph-name)
      (ekm-mode grob)))))

#(define (ekm-clef-modifier grob)
  (let* ((parent (ly:grob-parent grob Y)))
   (if (memq (ekm-mode parent) '(default schaeffer))
    (let* ((change
            (string-suffix? "_change" (ly:grob-property parent 'glyph-name "")))
           (size
            (+ ekm:clef-modifier-font-size
             (if change
              (cdr ekm:clef-change-font-size)
              (ly:grob-property parent 'font-size 0)))))
     (grob-interpret-markup grob
      (make-fontsize-markup size
       (ly:grob-property grob 'text ""))))
    empty-stencil)))

#(define (ekm-clef-modifier-alignment grob)
  (let* ((parent (ly:grob-parent grob Y))
         (name (ly:grob-property parent 'glyph-name))
         (i (string-index name #\_))
         (name (if i (string-take name i) name))
         (dir (ly:grob-property grob 'direction UP)))
   (third (ekm-clef-offset name dir))))

#(define (ekm-clef-mod trans style)
  (make-vcenter-markup
   (make-ekm-clef-modifier-markup trans style)))

#(define ekm:clef-attr `(
  (#\+ #f . on)
  (#\- #f . off)
  (#\_ ,DOWN . arrow)
  (#\^ ,UP . arrow)
))

#(define (ekm:make-clef-set name cue)
  (if ekm:clef-on
   (let* ((len (string-length name))
          (attr
           (and (> len 1)
                (assoc-ref ekm:clef-attr (string-ref name (1- len)))))
          (clef
           ((if cue make-cue-clef-set make-clef-set)
             (if attr (string-drop-right name 1) name)))
          (tab
           (if cue
           '((cueClefGlyph . "")
             (cueClefTransposition . 0)
             (cueClefTranspositionStyle . default))
           '((clefGlyph . "")
             (clefTransposition . 0)
             (clefTranspositionStyle . default)))))
    (for-each (lambda (m)
     (let ((e (assq (ly:music-property m 'symbol) tab)))
      (if e (set-cdr! e (ly:music-property m 'value)))))
     (extract-named-music clef 'PropertySet))
    (for-each (lambda (m)
     (if (eq? (caar tab) (ly:music-property m 'symbol))
      (ly:music-set-property! m 'value
       (format #f "~a_~d_~a~@[_~a~]"
        (cdar tab)
        (or (and attr (car attr))
            (if (zero? (cdadr tab)) 0
                (* (sign (cdadr tab)) (1+ (abs (cdadr tab))))))
        (cdaddr tab)
        (and attr (cdr attr))))))
     (extract-named-music clef 'PropertySet))
    clef)
   ((if cue make-cue-clef-set make-clef-set) name)))

clef =
#(define-music-function (name) (string?)
  (ekm:make-clef-set name #f))

cueClef =
#(define-music-function (name) (string?)
  (ekm:make-clef-set name #t))

ekmClefMode =
#(define-music-function (mode) (symbol?)
  #{
    \revert Staff.Clef.font-series
    \revert Staff.CueClef.font-series
    \revert Staff.CueEndClef.font-series
    \override Staff.Clef.font-series = #mode
    \override Staff.CueClef.font-series = #mode
    \override Staff.CueEndClef.font-series = #mode
  #})

ekmClefNormal = \ekmClefMode #'default


%% Time signature

#(define (ekm-time-subnum num)
  (or (assv-ref (ekm:asstl 'fraction 'time) num)
      (ekm:assid 'time "//")))

#(define (ekm-time-num l num)
  (if num
    (cond
      ((pair? (car l))
        (make-ekm-concat-markup
          (list
            (make-ekm-number-markup 'time (caar l))
            (make-general-align-markup Y DOWN
              (make-ekm-text-markup (ekm-time-subnum (cdar l)))))))
      ((integer? (car l))
        (make-ekm-number-markup 'time (car l)))
      (else
        (make-general-align-markup Y DOWN
          (make-ekm-text-markup (ekm-time-subnum (car l))))))
    (car l)))

#(define (ekm-time-join ls sep denom)
  (if (null? ls)
    ls
    (let join ((l ls))
      (cond
        ;; last element (no denominator)
        ((null? (cdr l))
          (cons (list (ekm-time-num l denom)) #f))
        ;; last two elements (last is denominator)
        ((and denom (null? (cddr l)))
          (cons (list (ekm-time-num l #t)) (ekm-time-num (cdr l) #t)))
        (else
          (let ((r (join (cdr l))))
            (set-car! r (cons* (ekm-time-num l denom) sep (car r)))
            r))))))

#(define (ekm-time-fraction fr st)
  (let* ((t (ekm-time-join
              (cond
                ((number? fr) (list fr))
                ((number-pair? fr) (list (car fr) (cdr fr)))
                (else fr))
              (make-general-align-markup Y -2.4
                (make-ekm-text-markup (ekm:assid 'time "/+")))
              #t))
         (num (make-line-markup (car t))))
    (make-vcenter-markup
      (if (or (not (cdr t)) (eq? 'single-digit st))
        num
        (make-override-markup
          '(baseline-skip . 0)
          (make-center-column-markup
            (list num (cdr t))))))))

#(define (ekm-time-list sig st)
  (make-override-markup
    '(baseline-skip . 0)
    (make-line-markup
      (car
        (ekm-time-join
          (map (lambda (fr) (ekm-time-fraction fr st)) sig)
          (make-ekm-ctext-markup CY (ekm:assid 'time "+"))
          #f)))))

#(define (ekm-time-plain sig)
  (map (lambda (s)
    (if (pair? s)
      (let ((dd (fold (lambda (n d)
                  (cond
                    ((pair? n) (* d (denominator (cdr n))))
                    ((integer? n) d)
                    (else (* d (denominator n)))))
                  1
                  s)))
        (map (lambda (n)
          (cond
            ((pair? n) (* dd (+ (car n) (cdr n))))
            (else (* dd n))))
          s))
      s))
    (if (number? sig) (list (list sig 1))
    (if (number? (car sig))
      (if (number? (cdr sig))
        (list (list (car sig) (cdr sig)))
        (list sig))
      sig))))

#(define (ekm-time-compound sig)
  (if (and (pair? sig) (pair? (car sig)))
    (ekm-time-list sig 'numbered)
    (ekm-time-fraction sig 'numbered)))

ekmCompoundMeter =
#(define-music-function (sig)
  (number-or-pair?)
  (let* ((pln (ekm-time-plain sig))
         (mlen (calculate-compound-measure-length pln))
         (mlen-moment (if (ly:version? < '(2 25)) mlen (ly:make-moment mlen)))
         (beatGrouping (calculate-compound-beat-grouping pln))
         (timesig (cons (ly:moment-main-numerator mlen-moment)
                        (ly:moment-main-denominator mlen-moment))))
    (if (ly:version? < '(2 25))
      #{
        \once \override Timing.TimeSignature.stencil =
          #(lambda (grob) (grob-interpret-markup grob (ekm-time-compound sig)))
        \set Timing.timeSignatureFraction = #timesig
        \set Timing.baseMoment = #(calculate-compound-base-beat pln)
        \set Timing.beatStructure = #beatGrouping
        \set Timing.beamExceptions = #'()
        \set Timing.measureLength = #mlen
      #}
      #{
        \once \override Timing.TimeSignature.stencil =
          #(lambda (grob) (grob-interpret-markup grob (ekm-time-compound sig)))
        \set Timing.timeSignature = #timesig
        \set Timing.beatBase = #(calculate-compound-beat-base pln)
        \set Timing.beatStructure = #beatGrouping
        \set Timing.beamExceptions = #'()
        \set Timing.measureLength = #mlen
      #})))

#(define (ekm-timesig grob)
  (let* ((fr (or (ly:grob-property grob 'time-signature #f)
                 (ly:grob-property grob 'fraction)))
         (st (ly:grob-property grob 'style))
         (sym (cond
               ((equal? '(4 . 4) fr) (ekm:assid 'time "C"))
               ((equal? '(2 . 2) fr) (ekm:assid 'time "|C"))
               (else #f))))
    (grob-interpret-markup grob
      (if (and sym (or (eq? 'C st) (eq? 'default st)))
        (make-ekm-ctext-markup CY sym)
        (ekm-time-fraction fr st)))))


%% Time signature new

#(define-markup-command (ekm-compound-meter layout props sig)
  (number-or-pair?)
  #:properties
   ((font-size 0)
    (denominator-style 'default)
    (nested-fraction-mixed #t)
    (nested-fraction-orientation 'default)
    (nested-fraction-relative-font-size '())
    (note-dots-direction CENTER)
    (note-flag-style '())
    (note-head-style 'metronome)
    (note-staff-position -2)
    (bar-thickness 0.25)
    (xy-padding 0.1))

  (define (ss y)
    (* y (ly:output-def-lookup layout 'staff-space) (magstep font-size)))

  (define (number num)
   (let* ((m nested-fraction-mixed)
          (o nested-fraction-orientation)
          (s nested-fraction-relative-font-size)
          (o (if (number? s)
              (if (negative? s)
               (case o
                ((default vertical) 'none)
                (else o))
               'horizontal)
              (case o
               ((default) (if m 'none 'horizontal))
               ((vertical) 'none)
               (else o))))
          (s (cond
              ((number? s) s)
              ((and (not m) (eq? 'horizontal o)) 0)
              (else -6))))
    (make-override-markup
     `((mixed . ,m)
       (fraction-style . ,o)
       (fraction-size . ,s)
       (fraction-align . ,(if (and m (eq? 'horizontal o)) (ss 2.04) -1))
       (bar-thickness . ,bar-thickness)
       (y-padding . 0)
       (xy-padding . ,xy-padding))
      (make-ekm-number-markup 'time num))))

  (define (translate x y sym)
    (make-translate-markup (cons x (ss y)) sym))

  (define (fraction sig)
    (let* ((num (make-ekm-join-line-markup
                  (translate 0 1 (make-ekm-text-markup (ekm:assid 'time "/+")))
                  (map number (if (pair? (car sig)) (car sig) (list (car sig))))))
           (den (cdr sig))
           (dur (and (eq? 'note denominator-style)
                     (positive? den)
                     (ly:number->duration (/ den)))))
      (cond
       ;; num note
       ((and dur (= 1 (ly:duration-scale dur)))
        (let ((style (if (symbol? note-head-style) note-head-style 'metronome)))
         (make-left-align-markup
          (make-combine-markup
           (make-center-align-markup num)
           (translate
            (- (interval-center (ly:stencil-extent
                (interpret-markup layout props
                 (make-override-markup `(style . ,style)
                  (make-ekm-note-by-number-markup
                   (ly:duration-log dur) 0 DOWN)))
                X)))
            (* note-staff-position 0.5)
            (make-override-markup
             `((style . ,style)
               (flag-style . ,note-flag-style)
               (dots-direction . ,note-dots-direction))
             (make-ekm-note-by-number-markup
              (ly:duration-log dur)
              (ly:duration-dot-count dur)
              DOWN)))))))
       ;; num
       ((eq? 'none denominator-style)
        (translate 0 -1 num))
       ;; num / den
       ((memq denominator-style '(diagonal slash))
        (make-stencil-markup
         (let ((b (third (ekm:asstl 'sign 'time))))
          (ekm:kern (* xy-padding (magstep font-size))
           (interpret-markup layout props num)
           (if b
             (ekm:text layout props b)
             (let ((h (ss 2)))
              (make-line-stencil (* bar-thickness (magstep font-size))
               (* 0.4 (- h)) (- h) (* 0.4 h) h)))
           (interpret-markup layout props
            (make-general-align-markup Y UP
             (translate 0 -2 (number den))))))))
       ;; num den
       (else
        (make-left-align-markup
         (make-combine-markup
          (make-center-align-markup num)
          (make-general-align-markup Y UP
           (make-center-align-markup (translate 0 -2 (number den))))))))))

  (define (element sig)
    (cond
     ((number? (cdr sig))
      (fraction sig))
     ((pair? (cdr sig))
      (fraction (tsig-abbr-expand sig)))
     (else
      (translate 0 -1 (number (car sig))))))

  (interpret-markup layout props
    (if (ly:version? < '(2 26))
      (ekm-time-compound sig)
      (cond
       ((number? sig)
        (element (list sig)))
       ((number? (cdr sig))
        (element sig))
       ((pair? (car sig))
        (make-ekm-join-line-markup
          (make-ekm-text-markup (ekm:assid 'time "+"))
          (map element sig)))
       (else
        (element sig))))))

#(define-public (ekm-time-signature grob)

  (define (symbol sig) (ekm:assid 'time sig))

  (let ((sig (ly:grob-property grob 'time-signature #f)))
   (if sig
    (let ((style (ly:grob-property grob 'style 'default)))
      (grob-interpret-markup grob
       (case style
        ((default C)
         (if (and (list? sig) (every symbol sig))
           (make-ekm-concat-markup
            (list-insert-separator (map symbol sig) #x2009))
           (let ((sym (symbol sig)))
            (if sym
              (make-ekm-text-markup sym)
              (make-ekm-compound-meter-markup sig)))))
        ((single-number single-digit)
         (if (number-pair? sig)
           (make-override-markup '(denominator-style . none)
             (make-ekm-compound-meter-markup sig))
           (make-ekm-compound-meter-markup sig)))
        (else ; numbered
          (make-ekm-compound-meter-markup sig)))))
    (ly:grob-property grob 'senza-misura-stencil))))

ekmSenzaMisuraTimeSignature =
#(define-music-function (style)
  (string?)
  #{
    \override Timing.TimeSignature.senza-misura-stencil =
     #(let ((sym (ekm:assid 'time style)))
       (if sym
        (lambda (grob) (ekm-ctext grob CY sym))
        ly:time-signature::print-x))
  #})


%% Cadenza signature

ekmCadenzaOn =
#(define-music-function (style)
  (string?)
  (let ((sym (ekm:assid 'time style)))
    (if sym
      #{
        \once \override Staff.TimeSignature.stencil =
          #(lambda (grob) (ekm-ctext grob CY sym))
        \time 1/1 % force printing
        \cadenzaOn
      #} #{
        \cadenzaOn
      #})))


%% Metronome mark

#(define-public (ekm-format-metronome event context)
  (let* ((precision (ly:context-property context 'tempoCountPrecision 1))
         (show (not (ly:context-property context 'tempoHideNote #f)))
         (text (ly:event-property event 'text))
         (dur (ly:event-property event 'tempo-unit))
         (count (ly:event-property event 'metronome-count))
         (format-number (lambda (count)
          (and (positive? count) (finite? count)
               (positive? precision) (finite? precision)
               (let* ((count (inexact->exact count))
                      (precision (inexact->exact precision))
                      (rounded (* (round (/ count precision)) precision)))
                 (number->string (if (integer? rounded)
                                     rounded
                                     (exact->inexact rounded)))))))
         (note
          (and show
               (ly:duration? dur)
               (make-general-align-markup Y DOWN
                (make-smaller-markup
                 (make-ekm-note-by-number-markup
                  (ly:duration-log dur)
                  (ly:duration-dot-count dur)
                  UP)))))
         (count-markup
          (cond
           ((number? count)
            (format-number count))
           ((number-pair? count)
            (make-concat-markup (list
             (format-number (car count))
             (make-ekm-lily-markup 'default '(#x2009 #x2013 #x2009)) ; THSP EN-DASH
             (format-number (cdr count)))))
           (else #f)))
         (note-markup
           (and note
                count-markup
                (make-line-markup (list note "=" count-markup))))
         (text-markup
          (and (not (null? text)) (make-bold-markup text))))
    (if text-markup
      (if note-markup
        (make-line-markup (list
          text-markup
          (make-ekm-with-parens-markup 'default 'parens note-markup)))
        text-markup)
      (or note-markup (make-null-markup)))))


%% Staff divider / separator

ekmStaffDivider =
#(define-music-function (dir)
  (ly:dir?)
  #{
    \once \override Staff.BarLine.stencil =
    #(lambda (grob)
      (ly:stencil-combine-at-edge
        (ly:bar-line::print grob)
        X RIGHT
        (grob-interpret-markup grob
          (make-with-dimensions-markup
            '(0 . 0) '(0 . 0)
            (make-general-align-markup
              Y (- dir)
              (make-ekm-text-markup (ekm:assid 'barline dir)))))
        0))
    \break
  #})

ekmSlashSeparator =
#(define-scheme-function (size)
  (number?)
  #{ \markup {
       \center-align
       \vcenter
       \override #'(font-size . -5)
       \ekm-text #(ekm:asslim 'separator 'default size #f)
     }
  #})


%% Note head

#(define (ekm:note val)
  (if (pair? val)
    (make-combine-markup
      (make-with-color-markup white (make-ekm-char-markup (cdr val)))
      (make-ekm-char-markup (car val)))
    (make-ekm-char-markup val)))

#(define (ekm-note grob log dir)
  (ekm:note (ekm:assld ekm-notehead-tab grob log dir)))

#(define ((ekm-notehead dir) grob)
  (grob-interpret-markup grob (ekm-note grob #f dir)))

#(define (ekm-stem-attachment grob)
  (let* ((stem (ly:grob-object grob 'stem))
         (dir (ly:grob-property stem 'direction))
         (d (ekm:assld ekm-notehead-tab grob #f dir))
         (md (ekm:md-glyph grob (if (pair? d) (car d) d))))
    (if (< dir 0) (second md) (third md))))

#(define-markup-command (ekm-note-by-number layout props log dot-count dir)
  (integer? integer? number?)
  #:properties ((font-size 0)
                (style '())
                (flag-style '())
                (dots-direction 0))

  (define (dots style note x)
   (if (positive? dot-count)
    (let* ((val (ekm:asstl 'dot style))
           (dot (ekm:text layout props (car val))))
     (ly:stencil-add
      (ly:stencil-translate
        (ekm-cat-dots dot-count dot)
        (cons
          (+ (cdr x)
             (* (ekm-extent dot X)
                (if (and (> log 2) (positive? dir))
                  (list-ref val (- (min log (1+ (length val))) 2)) 1)))
          (/ dots-direction 2)))
      note))
    note))

  (let ((val (ekm:asst 'note style log dir)))
   (if val
    ;; precomposed
    (let ((note (interpret-markup layout props (ekm:note val))))
      (dots style note (ly:stencil-extent note X)))
    ;; composite
    (let*
     ((staff-space (ly:output-def-lookup layout 'staff-space))
      (scale
       (/ (ly:output-def-lookup layout 'output-scale)
          (ly:output-def-lookup (ly:parser-lookup '$defaultpaper) 'output-scale)))
      (size
       (* (/ (ly:output-def-lookup layout 'text-font-size 11)
             (ly:output-def-lookup
              (ly:parser-lookup '$defaultpaper) 'text-font-size 11))
          (if (= scale staff-space)
           (magstep font-size)
           (/ (* staff-space (magstep font-size)) scale))))
      (val (ekm:asst ekm-notehead-tab style log dir))
      (head (interpret-markup layout props (ekm:note val)))
      (headx (ly:stencil-extent head X))
      (md (ekm:md-glyph head val))
      (md (if (negative? dir) (second md) (third md)))
      (attach (cons (interval-index headx (car md))
                    (interval-index (ly:stencil-extent head Y) (cdr md))))
      (thickness (* size (ekm:md 'stemThickness)))
      (stemx (car attach))
      (stems (ekm:sym (second (ekm:assq ekm-stemlength-tab flag-style)) dir))
      (stemy (* dir size
                (if (> log 2) (list-ref stems (- log 2)) (car stems))))
      ;; stem
      (sil
       (and
        (> log 0)
        (not (= dir CENTER))
        (ly:round-filled-box
          (if (< (abs (car md)) 0.001) ; epsilon
            (ordered-cons
              (- stemx (* 0.5 thickness))
              (+ stemx (* 0.5 thickness)))
            (ordered-cons
              stemx
              (+ stemx (* (- (sign dir)) thickness))))
          (ordered-cons stemy (cdr attach))
          (/ thickness 3))))
      ;; stem + flag
      (sil
       (if (and sil (> log 2))
        (ly:stencil-add
         (ly:stencil-translate
          (ekm:text layout props (ekm:asst ekm-flag-tab flag-style log dir))
          (cons
            (- (car attach) (if (negative? dir) 0 thickness))
            (* dir size (car stems))))
         sil)
        sil))
      ;; stem + flag + head
      (sil (if sil (ly:stencil-add sil head) head))
      (sil (dots flag-style sil headx)))
     sil))))

#(define-markup-command (ekm-note layout props dur dir)
  (ly:duration? number?)
  #:properties (ekm-note-by-number-markup)
  (ekm-note-by-number-markup layout props
    (ly:duration-log dur)
    (ly:duration-dot-count dur)
    dir))

#(define (ekm-cross-style grob)
  (if (ekm? grob)
    'cross
    (cross-style grob)))

xNotesOn = {
  \temporary \override NoteHead.style = #ekm-cross-style
  \temporary \override TabNoteHead.style = #ekm-cross-style
}

xNote =
#(define-music-function (note) (ly:music?)
  (if (eq? (ly:music-property note 'name) 'NoteEvent)
    #{ \tweak style #ekm-cross-style $note #}
    #{ \xNotesOn $note \xNotesOff #}))

deadNotesOn = \xNotesOn
deadNote = #xNote

ekmNameHeads =
\set shapeNoteStyles = ##(doName reName miName faName soName laName siName)
ekmNameHeadsMinor =
\set shapeNoteStyles = ##(laName siName doName reName miName faName soName)
ekmNameHeadsTi =
\set shapeNoteStyles = ##(doName reName miName faName soName laName tiName)
ekmNameHeadsTiMinor =
\set shapeNoteStyles = ##(laName tiName doName reName miName faName soName)

#(define-markup-command (ekm-rhythm layout props def)
  (string?)
  (let ((def (ekm:def-prefix def)))
   (stack-stencil-line 0
    (interpret-markup-list layout props
     (ekm:tokens 'rhythm 'default (ekm:mv (car def)) #f (cdr def))))))

#(define-markup-command (ekm-bar-line layout props text)
  (ekm-extext?)
  #:properties
   ((offset -0.5)
    (x-padding 0.75))
  (interpret-markup layout props
   (make-pad-x-markup x-padding
    (make-translate-scaled-markup (cons 0 offset)
     (make-ekm-text-markup text)))))


%% Note cluster

#(define (ekm:cluster grob)
  (let ((notes (ly:grob-object grob 'note-heads)))
   (if (ly:grob-array? notes)
     (let* ((notes (ly:grob-array->list notes))
            (bot (fold (lambda (nh b)
              (let ((p (ly:grob-property nh 'staff-position)))
                (ly:grob-set-property! nh 'transparent #t)
                (if (< p (car b)) (cons p nh) b)))
              (cons 999 #f)
              notes))
            (sym (ekm:assld (assq-ref ekm:types 'cluster) (cdr bot) #f #f))
            (top (fold (lambda (nh t)
              (ly:grob-set-property! nh 'style 'default)
              (max t (ly:grob-property nh 'staff-position)))
              -999
              notes))
            (dist (- top (car bot)))
            (cp (and (< dist (length (cddr sym)))
                     (list-ref (cddr sym) dist)))
            (stem (ly:grob-object grob 'stem))
            (dir (ekm-dir stem))
            (md (ekm:md-glyph (cdr bot)
                 (or cp (if (< dir 0) (cadar sym) (cddar sym))))))
       (ly:grob-set-property! (cdr bot) 'stem-attachment
         (if (< dir 0) (second md) (third md)))
       (ly:grob-set-property! stem 'avoid-note-head #t)
       (ly:grob-set-property! stem 'note-collision-threshold 0)
       (if (and (< dir 0) (> dist 0))
         (ly:grob-set-property! stem 'stem-begin-position
          (+ (ly:grob-property stem 'stem-begin-position) (second sym))))
       (ly:grob-set-property! (cdr bot) 'transparent #f)
       (ly:grob-set-property! (cdr bot) 'stencil
        (grob-interpret-markup grob
         (make-with-dimensions-from-markup
           (make-ekm-char-markup (third sym))
           (if cp
             (make-ekm-char-markup cp)
             (make-ekm-segment-bar-markup (first sym) (* 0.5 dist) Y))))))
     '())))

ekmCluster =
#(define-music-function (music) (ly:music?)
  #{
    \temporary \override NoteColumn.before-line-breaking = #ekm:cluster
    $music
    \revert NoteColumn.before-line-breaking
  #})

#(define (ekm:cluster-bar cluster)
  (let* ((span (ly:grob-object cluster 'notes))
         (ref (ly:grob-system (first span)))
         (bot (ly:grob-relative-coordinate (first span) ref Y))
         (top (ly:grob-relative-coordinate (second span) ref Y))
         (dist (- top bot))
         (sym (ekm:assld (assq-ref ekm:types 'cluster) (first span) #f #f))
         (cp (and (<= (* 2 dist) (length (cdddr sym)))
                  (list-ref (cddr sym)
                   (inexact->exact (truncate (* 2 dist)))))))
   (ly:stencil-translate-axis
    (grob-interpret-markup cluster
     (if cp
      (make-ekm-char-markup cp)
      (make-ekm-segment-bar-markup (first sym) dist Y)))
    bot Y)))

#(define (ekm:cluster-stem span default)
  (let* ((stems (map (lambda (nh) (ly:grob-object nh 'stem)) span))
         (down
          (negative? (apply +
           (map (lambda (stem)
            (if default
              (ly:grob-property stem 'default-direction)
              (ekm-dir stem)))
            stems)))))
   (cons* down stems)))

#(define (ekm:cluster-span cluster)
  (let* ((span (ly:grob-object cluster 'notes))
         (stem (ekm:cluster-stem span #f))
         (down (car stem))
         (nh ((if down first second) span))
         (sym (ekm:assld (assq-ref ekm:types 'cluster) nh #f #f))
         (md (ekm:md-glyph nh (if down (cadar sym) (cddar sym)))))
   (ly:grob-set-property! nh 'stem-attachment
     (if down (second md) (third md)))
   (if down
     (ly:grob-set-property! (second stem) 'stem-begin-position
      (+ (ly:grob-property (second stem) 'stem-begin-position) (second sym))))
   (for-each (lambda (nh)
     (ly:grob-set-property! nh 'transparent #t))
     span)
   (ly:grob-set-property! cluster 'after-line-breaking
     (lambda (cluster)
      (ly:grob-set-property! cluster 'stencil ekm:cluster-bar)))))

#(define-public (ekm:cluster-note nh) #t)

#(define (ekm:cluster? nh)
  (eq? ekm:cluster-note (ly:grob-property-data nh 'cross-staff)))

#(define (ekm:make-cluster engraver notes)
  (if (null? notes)
    #t
  (if (and (pair? (cdr notes))
           (ekm:cluster? (first notes)))
    (let* ((span (list (first notes) (second notes)))
           (stem (ekm:cluster-stem span #t))
           (cluster (ly:engraver-make-grob engraver 'NoteHead '())))
     (ly:grob-set-property! (second span) 'style
       (ly:grob-property (first span) 'style '()))
     (when (not (ekm:cluster? (second span))) ;; not chord
       (ly:grob-set-property! (second stem) 'direction DOWN)
       (ly:grob-set-property! (third stem) 'direction UP)
       (ly:grob-set-property!
        ((if (car stem) third second) stem) 'transparent #t))
     (ly:grob-set-property! (second stem) 'note-collision-threshold 0)
     (ly:grob-set-property! (second stem) 'avoid-note-head #t)
     (ly:grob-set-parent! cluster X (first span))
     (ly:grob-set-object! cluster 'notes span)
     (ly:grob-set-property! cluster 'stencil ekm:cluster-span)
     (ekm:make-cluster engraver (cddr notes)))
  (ekm:make-cluster engraver (cdr notes)))))

#(define-public (Ekm_span_cluster_engraver context)
  (let ((notes '())
        (sort-notes #f))
    (make-engraver

      (acknowledgers
       ((note-head-interface engraver grob source)
        (set! notes (cons grob notes))))

      ((process-acknowledged engraver)
       (if (any ekm:cluster? notes)
        (let ((sn (or sort-notes
                      (sort notes (lambda (x y) (ly:grob-vertical<? y x))))))
          (set! sort-notes sn)
          (ekm:make-cluster engraver sn)))
       (set! notes '())
       (set! sort-notes #f)))))

ekmCrossCluster =
#(define-music-function (music) (ly:music?)
  #{
    \temporary \override NoteHead.cross-staff = #ekm:cluster-note
    $music
    \revert NoteHead.cross-staff
  #})


%% Ledger line

#(define-markup-command (ekm-ledgered layout props txt)
  (ekm-extext?)
  #:properties ((font-size 0))
  (let* ((sym (if (pair? txt) txt (list txt)))
         (sil
          (interpret-markup layout props
            (make-ekm-text-markup (first sym)))))
    (if (null? (cdr sym))
      sil
      (let* ((x (ly:stencil-extent sil X))
             (y (ly:stencil-extent sil Y))
             (w (interval-length x))
             (ledger
               (if (eq? #t (second sym))
                 (ly:stencil-aligned-to
                   (make-line-stencil
                     (* (magstep font-size) (ekm:md 'legerLineThickness))
                     0 0
                     (+ w (* 2 (magstep font-size) (ekm:md 'legerLineExtension))) 0)
                   X LEFT)
                 (interpret-markup layout props
                   (make-ekm-text-markup (second sym)))))
             (ofs (* 0.5 (- w (ekm-extent ledger X)))))
        (ly:stencil-outline
          (apply ly:stencil-add
            (cons*
              sil
              (map (lambda (d)
                (ly:stencil-translate ledger (cons ofs (ekm-bound y d))))
                (cddr sym))))
          (make-filled-box-stencil x y))))))

#(define (ekm:ledgered ledgered txt)
  (if ledgered
    (make-ekm-ledgered-markup txt)
    (make-ekm-text-markup txt)))

#(define (ekm:is-ledgered sil)
  (let lookup ((expr (ly:stencil-expr sil)))
    (if (null? expr) #f
    (or
      (cond
        ((eq? 'named-glyph (car expr)) (string-suffix? "o" (last expr)))
        ((list? (car expr)) (lookup (car expr)))
        (else #f))
      (lookup (cdr expr))))))


%% Augmentation dot

#(define (ekm-cat-dots count dot)
  (let ((w (ekm-extent dot X)))
    (let cat ((c (max count 0))
              (r empty-stencil))
      (if (zero? c) r
        (cat (1- c) (ly:stencil-stack r X RIGHT dot w))))))

#(define (ekm-dots grob)
  (ekm-cat-dots
    (ly:grob-property grob 'dot-count)
    (ekm-ctext grob 0 (car (ekm:asstl 'dot 'default)))))


%% Flag / Grace note slash

#(define ekm-stemlength-tab '())

#(define (ekm-set-stemlength! len log cp)
  (let ((e (assv-ref ekmd:glyphs cp)))
    (if e
      (if (number? (cdr (first e)))
        (list-set! (car len) (- log 2) (cdr (first e)))
        (list-set! (cdr len) (- log 2) (cdr (second e)))))))

#(define (ekm-init-stemlength)
  (let iter-s ((tab ekm-flag-tab))
    (if (null? tab) #t
      (let* ((s (caar tab))
             (len (cons
              (list 3.5 0.132 0.128 -0.448 -1.244 -2.076 -2.812 -3.608 -4.684)
              (list 3.5 -0.04 -0.088 0.376 1.172 1.9 2.592 3.324 4.064))))
        (let iter-f ((t (cdar tab)))
          (if (null? t)
            (let* ((nom (caar len))
                   (down (cons* nom (map (lambda (y) (abs (- y nom))) (cdar len))))
                   (nom (cadr len))
                   (up (cons* nom (map (lambda (y) (+ nom y)) (cddr len)))))
              (set! ekm-stemlength-tab
                (append ekm-stemlength-tab (list
                  (list s len (cons down up))))))
            (let ((e (car t)))
              (ekm-set-stemlength! len (car e) (cadr e)) ; DOWN
              (ekm-set-stemlength! len (car e) (cddr e)) ; UP
              (iter-f (cdr t)))))
        (iter-s (cdr tab))))))

#(define (ekm-stem-print grob)
  (let* ((flag (ly:grob-object grob 'flag))
         (dir (ly:grob-property grob 'direction))
         (len (second (ekm:assq ekm-stemlength-tab
          (if (null? flag) 'default (ly:grob-property flag 'style))))))
  (ly:grob-set-nested-property! grob '(details lengths)
    (if (< dir 0) (car len) (cdr len)))
  (ly:stem::print grob)))

#(define (ekm-flag grob)
  (let* ((stem (ly:grob-parent grob X))
         (dir (ly:grob-property stem 'direction))
         (log (ly:grob-property stem 'duration-log))
         (style (ly:grob-property grob 'style))
         (len (first (ekm:assq ekm-stemlength-tab style)))
         (flag (grob-interpret-markup grob
                (make-ekm-text-markup (ekm:asst ekm-flag-tab style log dir)))))
    (ly:stencil-translate
      (if (equal? "grace" (ly:grob-property grob 'stroke-style))
        (let ((sym (ekm:asst 'grace style log dir)))
          (ly:stencil-add
            flag
            (grob-interpret-markup grob
              (make-translate-scaled-markup
                (cdr sym)
                (make-ekm-text-markup (car sym))))))
        flag)
      (cons
        (- (* (ly:grob-property stem 'thickness) (ly:staff-symbol-line-thickness grob)))
        (- (list-ref (if (< dir 0) (car len) (cdr len)) (- log 2)))))))


%% Rest

#(define-markup-command
  (ekm-mmr layout props style oneline ledgered measures limit width space ssp)
  (symbol? boolean? boolean? index? integer? number? number? boolean-or-number?)
  #:properties ((font-size 0))
  (if (> measures limit)
    (interpret-markup layout props
      (make-ekm-segment-bar-markup (ekm:asstl 'mmrest style) width X))
    (let* ((ssp (or ssp (ly:output-def-lookup layout 'staff-space)))
           (cts
             (let cnt ((m measures) (d '(8 4 2 1)) (c '()))
               (if (null? d)
                 (reverse c)
                 (cnt (remainder m (car d))
                      (cdr d)
                      (cons* (quotient m (car d)) c)))))
           (sils
             (reverse (fold (lambda (ct log sil)
               (if (zero? ct) sil
               (let con ((c ct) (s sil))
                 (if (zero? c) s
                 (let ((rest
                        (interpret-markup layout props
                          (ekm:ledgered ledgered
                            (ekm:asst ekm-rest-tab style log (ekm:mv ledgered))))))
                   (con
                    (1- c)
                    (cons*
                      (if ((if oneline = <) log 0)
                        rest
                        (ly:stencil-translate-axis rest (if oneline (- ssp) ssp) Y))
                      s)))))))
               '() cts '(-3 -2 -1 0))))
           (pad (if (< (length sils) 2)
                  0
                (if (>= space 0)
                  space
                  (/ (fold (lambda (s w) (- w (ekm-extent s X)))
                       width sils)
                     (1- (length sils)))))))
      (stack-stencil-line pad sils))))

#(define (ekm-rest grob)
  (let ((ledgered (ekm:is-ledgered (ly:rest::print grob))))
    (grob-interpret-markup grob
      (ekm:ledgered ledgered
        (ekm:assld ekm-rest-tab grob #f (ekm:mv ledgered))))))

#(define (ekm-mmr grob)
  (let* ((org (ly:multi-measure-rest::print grob))
         (staff (ly:grob-object grob 'staff-symbol))
         (lines (ly:grob-property staff 'line-count))
         (lpos (ly:grob-property staff 'line-positions (ekm-linepos lines)))
         (pos (inexact->exact (ly:grob-property grob 'staff-position 0)))
         (oneline (= 1 lines))
         (measures (ly:grob-property grob 'measure-count))
         (limit (ly:grob-property grob 'expand-limit))
         (ledgered
          (if (> measures limit)
            (not (memv (if oneline pos (+ 2 pos)) lpos))
            (ekm:is-ledgered org)))
         (sil
          (grob-interpret-markup grob
            (make-ekm-mmr-markup
              (ly:grob-property grob 'style 'default)
              oneline ledgered measures limit
              (ekm-extent org X) -1
              (ly:grob-property staff 'staff-space #f))))
         (sil (ly:stencil-aligned-to sil X CENTER))
         (lb (ly:spanner-bound grob LEFT))
         (rb (ly:spanner-bound grob RIGHT))
         (refp (ly:grob-common-refpoint lb rb X))
         (sp (ly:grob-property grob 'spacing-pair
               '(break-alignment . break-alignment)))
         (l (ly:paper-column::break-align-width lb (car sp)))
         (r (ly:paper-column::break-align-width rb (cdr sp))))
    (ly:stencil-translate-axis
      sil
      (+ (* 0.5 (- (car r) (cdr l)))
         (- (cdr l) (ly:grob-relative-coordinate grob refp X)))
      X)))

#(define (ekm-mmr-number grob)
  (let ((num (ly:grob-property grob 'text #f)))
    (if num
      (grob-interpret-markup grob
        (make-ekm-number-markup 'time (string->number num)))
      empty-stencil)))

#(define-markup-command
  (ekm-rest-by-number layout props log dot-count)
  (integer? integer?)
  #:properties ((font-size 0)
                (ledgers '(-1 0 1))
                (style '()))
  (let* ((ledgered (memv log ledgers))
         (rest
          (ekm-center 2
            (interpret-markup layout props
              (ekm:ledgered ledgered
                (ekm:asst ekm-rest-tab style log (ekm:mv ledgered))))))
         (dot (and (> dot-count 0)
                   (ekm:text layout props (car (ekm:asstl 'dot 'note))))))
    (if dot
      (ly:stencil-stack rest X RIGHT
        (ekm-cat-dots dot-count dot)
        (* (ekm-extent dot X)
           (if (and ledgered (<= -1 log 1)) 2
           (if (> log 2) (/ (- 10 log) 7)
           1))))
      rest)))

#(define-markup-command
  (ekm-multi-measure-rest-by-number layout props measures)
  (index?)
  #:properties ((font-size 0)
                (style '())
                (expand-limit 10)
                (word-space)
                (width 8)
                (multi-measure-rest-number #t))
  (let* ((bar (> measures expand-limit))
         (mmr (interpret-markup layout props
                (make-ekm-mmr-markup
                  (if (null? style) 'default style)
                  #f #f measures expand-limit width word-space #f))))
    (if (or bar
            (and multi-measure-rest-number (> measures 1)))
      (let ((num (interpret-markup layout props
                   (make-fontsize-markup -2
                     (make-ekm-number-markup 'time measures)))))
        (ly:stencil-combine-at-edge
          mmr
          Y UP
          (ly:stencil-translate-axis
            num
            (- (interval-center (ly:stencil-extent mmr X))
               (interval-center (ly:stencil-extent num X)))
            X)
          (if bar 0 (* 0.8 (ly:output-def-lookup layout 'staff-space)))))
      mmr)))

#(define-markup-command (ekm-rest layout props duration)
  (ly:duration?)
  #:properties (ekm-rest-by-number-markup
                ekm-multi-measure-rest-by-number-markup)
  (let ((measures (ly:duration-scale duration))
        (mmr? (chain-assoc-get 'multi-measure-rest props)))
    (if (and (index? measures) mmr?)
      (ekm-multi-measure-rest-by-number-markup layout props measures)
      (ekm-rest-by-number-markup layout props
        (ly:duration-log duration)
        (ly:duration-dot-count duration)))))


%% Parenthesis

#(define ekm-parens-style '(
  (default . 0)
  (parens . 0)
  (parenthesized . 0)
  (bracket . 1)
  (bracketed . 1)
  (brace . 2)
  (angle . 3)))

#(define (ekm-parens use-style fall-back-style style)
  (let* ((tab (ekm:asstl 'parens use-style))
         (style (if (number? style) style (assq-ref ekm-parens-style style)))
         (sym (and style
                   (if (< style (length tab)) (list-ref tab style) (first tab)))))
   (cond
    ((eq? #f sym)
     '(#f . #f))
    ((symbol? (car sym))
     (let ((p (ekm-parens
               (if (symbol? fall-back-style) fall-back-style (car sym)) 'ekm style)))
      (cons ((cdr sym) use-style (car p))
            ((cdr sym) use-style (cdr p)))))
    (else
     sym))))

#(define-markup-command (ekm-with-parens layout props use-style style arg)
  (symbol? symbol? markup?)
  #:properties ((fall-back-style '()))
  (let ((p (ekm-parens use-style fall-back-style style)))
   (interpret-markup layout props
    (make-concat-markup (list
     (make-ekm-text-markup (car p))
     arg
     (make-ekm-text-markup (cdr p)))))))


%% System start delimiter

#(define-markup-command (ekm-system-start layout props style size)
  (symbol? number?)
  #:properties ((font-size 0)
                (thickness 0.45))
  (let* (;; select
         (e (ekm:asslim 'systemstart style size LEFT))
         (e (if (pair? e) e (list e)))
         (l (length e))
         (txt (first e))
         ;; scale
         (sc (if (< 1 l) (second e) 255/1000))
         (sc (if (>= sc 0) (* size sc) (abs sc)))
         (prp (cons
               `((font-size .
                  ,(+ font-size (magnification->font-size sc))))
                props))
         (sil (if txt
                (ly:stencil-aligned-to
                  (interpret-markup layout prp
                    (make-ekm-text-markup txt))
                  Y DOWN)
                #f))
         ;; stretch
         (sil (if (and sil (< 2 l) (third e))
                (ly:stencil-scale sil 1 (/ size (third e)))
                sil)))
    (if (< 6 l)
      (if sil
        ;; lengthen with end/middle segments
        (let* ((x (ly:stencil-extent sil X))
               (w (interval-length x))
               (h (interval-length (ly:stencil-extent sil Y)))
               (end (* h (fourth e)))
               (mid (* h (fifth e)))
               (add (- size h))
               (fitb (cons end (/ (- size mid) 2)))
               (fitt (cons (/ (+ size mid) 2) (- size end)))
               (fitw (cons (* (sixth e) w) (* (seventh e) w)))
               (over (/ (interval-length fitw) 8)))

          (define (mask y)
            (stencil-with-color (make-filled-box-stencil x y) white))

          (ly:stencil-add
            sil
            (ly:stencil-translate-axis sil add Y)
            (mask (cons end (- size end)))
            (ly:stencil-translate-axis sil (/ add 2) Y)
            (mask fitb)
            (mask fitt)
            (make-filled-box-stencil fitw (interval-widen fitb over))
            (make-filled-box-stencil fitw (interval-widen fitt over))))

        ;; lengthen with bottom/top-text
        (let* ((eb (interpret-markup layout prp
                     (make-ekm-text-markup (fourth e))))
               (et (interpret-markup layout prp
                     (make-ekm-text-markup (fifth e))))
               (fitw (cons (* (sixth e) sc) (* thickness sc)))
               (over (/ (interval-length fitw) 8))
               (sil (ly:stencil-add
                      eb
                      (ly:stencil-translate-axis et size Y)
                      (make-filled-box-stencil fitw
                        (interval-widen (cons 0 size) over)))))
          (ly:stencil-outline
            sil
            (make-filled-box-stencil fitw (ly:stencil-extent sil Y)))))
      sil)))

#(define (ekm-system-start grob)
  (let* ((style (ly:grob-property grob 'style))
         (line (ly:grob-set-property! grob 'style 'bar-line))
         (line (ly:system-start-delimiter::print grob)))
    (if (ly:stencil? line)
      (let* ((lext (ly:stencil-extent line Y))
             (size (interval-length lext))
             (sil (grob-interpret-markup grob
                    (make-override-markup
                      `(thickness . ,(ly:grob-property grob 'thickness))
                    (make-ekm-system-start-markup style size))))
             (ext (ly:stencil-extent sil Y)))
        (ly:stencil-translate-axis
          sil
          (- (car lext) (car ext) (/ (- (interval-length ext) size) 2))
          Y))
      empty-stencil)))


%% Dynamic

#(define-markup-command (ekm-dynamic layout props def)
  (string?)
  (interpret-markup layout props
    (let ((sym (ekm:assid 'dynamic def MAIN)))
      (if sym
        (make-ekm-text-markup sym)
        (make-ekm-def-markup 'dynamic def)))))

#(define (ekm-dyntext grob)
  (let ((def (ly:grob-property grob 'text)))
    (grob-interpret-markup grob
      (if (string? def) (make-ekm-dynamic-markup def) def))))

#(define (ekm-dynamic-parens style sym)
  (make-general-align-markup Y -0.5
   (make-fontsize-markup -1
    (make-ekm-lily-markup 'sans sym))))

ekmParensDyn =
#(define-event-function (style dyn)
  (symbol? ly:event?)
  (let ((p (ekm-parens 'dynamic #f style)))
    (make-music 'AbsoluteDynamicEvent
      'text
      (make-concat-markup (list
        (car p) (make-hspace-markup 0.6)
        (make-ekm-dynamic-markup (ly:music-property dyn 'text))
        (make-hspace-markup 0.2) (cdr p))))))

ekmParensHairpin =
#(define-music-function (style)
  (symbol?)
  #{
    \once \override Hairpin.stencil =
    #(lambda (grob)
      (let* ((p (ekm-parens 'hairpin #f style))
             (l (ekm-ctext grob CY (car p)))
             (r (ekm-ctext grob CY (cdr p)))
             (sp 0.6)
             (x (+ (ekm-extent l X) sp)))
        (ly:grob-set-property! grob 'shorten-pair (cons x x))
        (ly:stencil-combine-at-edge
        (ly:stencil-combine-at-edge
          l X RIGHT (ly:hairpin::print grob) sp) X RIGHT r sp)))
  #})


%% Script

#(define (ekm-script grob)
  (let* ((dir (ly:grob-property grob 'direction))
         (d (ly:grob-property grob 'details #f)))
    (ekm-ctext grob CX
      (ekm:sym
        (if d
          (assq-ref d 'text)
          (ekm:assid 'script (cadr (ly:grob-property grob 'script-stencil))))
        (if d (ekm:reverse dir) dir)))))

ekmScript =
#(define-music-function (name text)
  (symbol? ekm-extext?)
  (make-articulation name
    'tweaks `((details . ((text . ,text))))))

ekmScriptSmall =
#(define-music-function (name text)
  (symbol? ekm-extext?)
  (make-articulation name
    'tweaks `((details . ((text . ,text))) (font-size . -3))))

#(define-markup-command (ekm-script layout props style dir)
  (string-or-symbol? ly:dir?)
  (interpret-markup layout props
    (make-ekm-text-markup
      (ekm:sym
        (if (string? style)
          (ekm:assid 'script style)
          (assq-ref (ekm:asstl 'spanner style) 'text))
        dir))))

#(define-markup-command (ekm-toe-heel-tie layout props left right)
  (ekm-extext? ekm-extext?)
  #:properties
   ((direction)
    (x-padding 0))
  (let ((mk (make-concat-markup
             (list (make-ekm-text-markup left)
                   (make-hspace-markup x-padding)
                   (make-ekm-text-markup right))))
        (tie (ekm:sym (ekm:assid 'toeheel 'tie) direction)))
   (if (ekm-draw? tie)
    (interpret-markup layout props
     (make-override-markup
      (map cons '(shorten-pair height-limit thickness offset) (cdr tie))
      (make-tie-markup mk)))
    (ly:stencil-aligned-to
     (ly:stencil-add
      (ly:stencil-aligned-to
        (interpret-markup layout props mk)
        X 0)
      (ly:stencil-aligned-to
        (interpret-markup layout props (make-ekm-text-markup tie))
        X 0))
     X LEFT))))

#(define ekm-toe-heel-tab '(
  rtoe ltoe rheel lheel
))

#(define (ekm-toe-heel grob left right)

  (define (assoc tab art comp)
    (let ((v (list-ref tab
              (list-index (lambda (x) (eq? x art)) ekm-toe-heel-tab))))
      (cons* (ekm:assid 'toeheel (car v)) v comp)))

  (if (ekm? grob)
   (let* ((style (ly:grob-property grob 'toe-heel-style 'default))
         (tab (assoc-get style toe-heel-styles))
         (r (assoc tab right '()))
         (l (assoc tab left (cdr r)))
         (comp (ekm:assid 'toeheel (cdr l))))
    (grob-interpret-markup grob
     (if comp
      (make-ekm-text-markup comp)
      (make-override-markup
       `((direction . ,(cdr (second l)))
         (x-padding . ,(abs (+ (cdar l) (cdar r)))))
       (make-ekm-toe-heel-tie-markup (caar l) (caar r))))))
   (toe-heel-subst-stencil grob left right)))

rtoeheel =
  \tweak stencil #(lambda (grob) (ekm-toe-heel grob 'rtoe 'rheel))
  \rtoe

ltoeheel =
  \tweak stencil #(lambda (grob) (ekm-toe-heel grob 'ltoe 'lheel))
  \ltoe

rheeltoe =
  \tweak stencil #(lambda (grob) (ekm-toe-heel grob 'rheel 'rtoe))
  \rheel

lheeltoe =
  \tweak stencil #(lambda (grob) (ekm-toe-heel grob 'lheel 'ltoe))
  \lheel


%% Multi-segment spanner

#(define (ekm:make-tempo tempo)
  `((zigzag-length . ,(round (if (pair? tempo) (car tempo) tempo)))
    (zigzag-width . ,(round (if (pair? tempo) (cdr tempo) tempo)))))

#(define (ekm:tempo grob)
  (cons (ly:grob-property grob 'zigzag-length 0)
        (ly:grob-property grob 'zigzag-width 0)))

#(define (ekm-segment-spanner grob tab tempo text)
  (let* ((sil (ly:grob-property grob 'stencil))
         (lsil (ly:stencil-translate-axis
                (ekm-ctext grob 0 (or (ekm:sym text LEFT) 0))
                (car (ly:stencil-extent sil X))
                X))
         (rsil (ekm-ctext grob 0 (or (if (pair? text) (cdr text) #f) 0)))
         (lext (ekm-extent lsil X))
         (rext (ekm-extent rsil X))
         (orig (ly:grob-original grob))
         (siblings (if (ly:grob? orig) (ly:spanner-broken-into orig) '()))
         (len
          (fold (lambda (g l)
           (cons*
            (+ (first l)
               (- (interval-length
                   (ly:stencil-extent (ly:grob-property g 'stencil) X))
                  lext rext))
            (if (eq? g grob) (list (car l)) l)))
           '(0)
           (if (null? siblings) (list grob) siblings)))
         (tmpdir (- (cdr tempo) (car tempo)))
         (tmpcnt (1+ (abs tmpdir)))
         (tmplen (/ (first len) tmpcnt))
         (tmpidx (iota tmpcnt (car tempo) (if (<= 0 tmpdir) 1 -1)))
         (len (take-right len 2)))

    (define (segments)
      (let-values (((i prv) (floor/ (second len) tmplen))
                   ((j rem) (floor/ (first len) tmplen)))
        (if (= i j)
          (list
            (cons
              (list-ref tmpidx (inexact->exact i))
              (- (first len) (second len)))
            '(#t . 0))
          (append
            (list
              (cons
                (if (> 0.1 prv) #f (list-ref tmpidx (inexact->exact i)))
                (- tmplen prv)))
            (map
              (lambda (s) (cons s tmplen))
              (list-tail
                (take tmpidx (inexact->exact j))
                (inexact->exact (if (> 0.1 prv) i (1+ i)))))
            (list
              (cons
                (if (> 0.1 rem) #f (list-ref tmpidx (inexact->exact j)))
                rem)
              '(#t . 0))))))

    (fold (lambda (s sil)
      (if (car s)
        (ly:stencil-stack
          sil X RIGHT
          (if (eq? #t (car s))
            rsil
            (let ((seg (ekm:asst tab #f (abs (car s)) (car s))))
              (grob-interpret-markup grob
                (make-ekm-chars-markup (make-list
                  (inexact->exact (round
                    (/ (cdr s) (ekm-extent (ekm-cchar grob 0 seg) X))))
                  seg)))))
          0)
        sil))
      lsil
      (segments))))

#(define (ekm-spanner grob)
  (let ((tab (ekm:asstl 'spanner (ly:grob-property grob 'style 'line)))
        (text (ly:grob-property grob 'text #f)))
    (ly:grob-set-property! grob 'stencil
      (if (null? tab)
        ly:line-spanner::print
        (ekm-segment-spanner grob
          tab
          (ekm:tempo grob)
          (or (and text (second text)) (assq-ref tab 'text)))))))

#(define (ekm-trill? s)
  (let ((t (string-prefix-length "trill-" (symbol->string s))))
    (if (< 4 t) t #f)))

ekmStartSpan =
#(define-event-function (style tempo text)
  (symbol? number-or-pair? ekm-extext?)
  (let* ((t (ekm-trill? style))
         (s (symbol->string style))
         (s (if t (string-drop s t) s)))
    (make-music
      (if t 'TrillSpanEvent 'TextSpanEvent)
      'span-direction START
      'tweaks
       (cons*
        `(style . ,(if (string-null? s) 'trill (string->symbol s)))
        `(text . ,(make-ekm-wrap-markup text))
        (ekm:make-tempo tempo)))))

ekmStartSpanMusic =
#(define-music-function (style tempo text music)
  (symbol? number-or-pair? ekm-extext? ly:music?)
  (if (ekm-trill? style)
    #{
      \once \override TrillSpanner.after-line-breaking = #ekm-spanner
      $music \ekmStartSpan #style #tempo #text
    #}
    #{
      \once \override TextSpanner.after-line-breaking = #ekm-spanner
      $music \ekmStartSpan #style #tempo #text
    #}))


%% Trill span

ekmStartTrillSpan =
#(define-event-function (tempo)
  (number-or-pair?)
  (make-music 'TrillSpanEvent
    'span-direction START
    'tweaks (ekm:make-tempo tempo)))


%% Trill pitch

#(define (ekm-trillpitch-head grob)
  (grob-interpret-markup grob
    (ekm-note
      (ly:grob-property grob 'style)
      (ly:grob-property grob 'duration-log)
      UP)))

#(define (ekm-calc-parenthesis-stencils grob)
  (let ((p (ekm-parens 'accidental #f (ly:grob-property grob 'style))))
    (list (ekm-ctext grob CX (car p))
          (ekm-ctext grob CX (cdr p)))))

ekmPitchedTrill =
#(define-music-function (head parens main aux)
  (symbol? symbol? ly:music? ly:music?)
  #{
    \once \override TrillPitchHead.style = #head
    \once \override TrillPitchParentheses.style = #parens
    \pitchedTrill $main $aux
  #})


%% Laissez vibrer

#(define (ekm-lvtie grob)
  (let* ((p (fourth (ly:grob-property grob 'control-points)))
         (size (cdr (ly:grob-property grob 'minimum-X-extent '(0 . 0))))
         (sym (ekm:asslim 'lv 'default size
                (ly:grob-property grob 'direction))))
    (ly:stencil-translate
      (ekm-ctext grob 0 sym)
      (cons (- (car p) 1.2) (cdr p)))))

ekmLaissezVibrer =
#(define-event-function (size)
  (number?)
  (make-music 'LaissezVibrerEvent
    'tweaks
    `((minimum-X-extent . ,(cons 0 size)))))


%% Breathing sign / Caesura

ekmBreathing =
#(define-music-function (txt)
  (ekm-extext?)
  (make-music 'BreathingEvent
    'tweaks
    `((text .
      ,(make-translate-scaled-markup '(0 . -0.5)
        (make-ekm-text-markup txt))))))


%% Bar line

#(define ((make-ekm-old-bar-line type name) grob extent)
  (let* ((sym (ekm:assid type name))
         (scale (third sym))
         (sil (ekm-ctext grob (if scale CXY CY) (car sym)))
         (sil (if (second sym)
                sil (ly:make-stencil "" (ly:stencil-extent sil X) '(0 . 0)))))
    (if scale ; segno
      (let* ((th (layout-line-thickness grob))
             (bth (* (ly:grob-property grob 'hair-thickness 1) th))
             (bext (bar-line::widen-bar-extent-on-span grob extent))
             (bar (bar-line::draw-filled-box (cons 0 bth) bext bth bext grob))
             (kern (* (ly:grob-property grob 'segno-kern 1) th scale)))
        (ly:stencil-add
          sil
          (ly:stencil-translate-axis
            (ly:stencil-combine-at-edge bar X LEFT bar kern)
            (* 1/2 kern)
            X)))
      sil)))

#(define ((make-ekm-bar-line type name) is-span grob extent)
  ((make-ekm-old-bar-line type name) grob extent))

#(define (ekm-bar-init type)
  (for-each (lambda (e)
    (if (char? (car e))
      (add-bar-glyph-print-procedure (string (car e))
        (if (ly:version? < '(2 25))
          (make-ekm-old-bar-line type (car e))
          (make-ekm-bar-line type (car e))))
      (apply define-bar-line e)))
    (ekm:assid type #f)))


%% Percent repeat

#(define (ekm-repeat grob)
  (let ((sym (ekm:assid 'percent "/"))
        (cnt (ly:event-property (event-cause grob) 'slash-count)))
    (ly:stencil-combine-at-edge
      point-stencil
      X RIGHT
      (grob-interpret-markup grob
        (make-ekm-concat-markup (make-list cnt sym)))
      1.3)))

#(define (ekm-doublerepeat grob)
  (ekm-ctext grob 0 (ekm:assid 'percent "//")))

#(define (ekm-percent grob)
  (ekm-ctext grob 0 (ekm:assid 'percent "%")))

#(define (ekm-doublepercent grob)
  (ekm-ctext grob CXY (ekm:assid 'percent "%%")))


%% Tremolo mark

#(define ((ekm-repeat-tremolo text) grob)
  (let ((stem (ly:grob-parent grob X)))
   (if (null? (ly:grob-object stem 'beam))
    (let* ((style (ly:grob-property grob 'shape))
           (cnt (min (ly:grob-property grob 'flag-count) 5))
           (thickness (ly:grob-property grob 'beam-thickness))
           (dir (ly:grob-property stem 'direction))
           (y (if (eq? 'ekm style)
                (* (- (interval-length (ly:grob-property stem 'Y-extent)) 1.96) -0.5 dir)
                (* (1- cnt)
                   (if (inf? (car (ly:grob-property stem 'X-extent))) 0.4 -0.4)
                   dir))))
     (ly:stencil-translate
      (grob-interpret-markup grob
        (if text
          (make-ekm-ctext-markup STEMCXY
            (or (and (string? text) (ekm:assid 'stem text dir))
                text))
          (make-ekm-text-markup
           (if (< thickness 0.48)
            (or (ekm:asst 'tremolo 'cue cnt dir)
                (let* ((bar (grob-interpret-markup grob
                             (make-ekm-text-markup
                              (ekm:asst 'tremolo style 1 dir))))
                       (bar (ly:stencil-scale bar 1 (/ thickness 0.48))))
                 (make-stencil-markup
                  (ly:stencil-aligned-to
                    (stack-stencils Y UP (- 0.5 thickness) (make-list cnt bar))
                    Y 0))))
            (ekm:asst 'tremolo style cnt dir)))))
      (cons 0 y)))
   (ly:stem-tremolo::print grob))))

ekmTremolo =
#(define-music-function (text music)
  (ekm-extext? ly:music?)
  #{
    \override StemTremolo.shape = #'ekm
    \override StemTremolo.stencil = #(ekm-repeat-tremolo text)
    $music
    \revert StemTremolo.shape
    \revert StemTremolo.stencil
  #})


%% Symbol on stem

#(define ((ekm-stem text) grob)
  (let* ((stem (ly:stem::print grob))
         (dir (ly:grob-property grob 'direction))
         (sym (grob-interpret-markup grob
           (make-ekm-ctext-markup STEMCX
             (or (and (string? text) (ekm:assid 'stem text dir))
                 text)))))
    (if (null? stem)
      empty-stencil
      ;; set center of symbol relative to stem start at 1.5 + 0.3366 = 1.8366
      (ly:stencil-combine-at-edge
        stem Y (- dir) sym (- (* (ekm-extent sym Y) -0.5) 1.8366)))))

ekmStem =
#(define-music-function (text music)
  (ekm-extext? ly:music?)
  #{
    \override Stem.stencil = #(ekm-stem text)
    $music
    \revert Stem.stencil
  #})


%% Scoop / Plop

#(define-markup-command (ekm-scoop layout props dir)
  (ly:dir?)
  (let* ((sil (interpret-markup layout props
                (make-ekm-text-markup (ekm:asst 'brass 'scoop 0 dir))))
         (xext (ly:stencil-extent sil X))
         (h (ekm-extent sil Y)))
    (ly:stencil-outline sil
      (make-filled-box-stencil xext
        (if (<= 0 dir)
          (cons (- (- h 0.35)) (+ h 0.35))
          (cons (- (+ h 0.35)) (- h 0.35)))))))

ekmScoop =
#(define-music-function (dir music)
  (ly:dir? ly:music?)
  #{
    \set fingeringOrientations = #'(left)
    \override Fingering.padding = #0.2
    #(music-map
      (lambda (m)
        (if (music-is-of-type? m 'note-event)
          (begin
            (ly:music-set-property! m 'articulations
              (cons
                (make-music 'FingeringEvent
                  'text (if (<= 0 dir) "S" "P")
                  'tweaks `((stencil . ,(ekm-fingering 5))))
                (ly:music-property m 'articulations)))
            (make-music 'EventChord
              'elements (list m)))
          m))
      music)
    \revert Fingering.padding
    \unset fingeringOrientations
  #})


%% Arpeggio

#(define (ekm-arpeggio grob)
  (if (ekm? grob)
   (let* ((style (ly:grob-property grob 'style 'default))
          (dir (ly:grob-property grob 'arpeggio-direction 0))
          (sym (ekm:asst 'arpeggio style dir dir))
          (bot (make-ekm-text-markup (first sym)))
          (top (make-ekm-text-markup (third sym)))
          (pos (ly:grob-property grob 'positions))
          (cnt (inexact->exact (round
                (- (interval-length pos) (ekm-dim grob bot X) (ekm-dim grob top X))))))
    (ly:stencil-translate
      (ly:stencil-rotate
        (grob-interpret-markup grob
          (make-ekm-concat-markup
            (append!
              (list bot)
              (make-list (max cnt 0) (second sym))
              (list top))))
        90 -1 0)
      ;; for left bearing -60 upm
      (cons 0.3 (- (car pos) 0.4))))
   (ly:arpeggio::print grob)))

arpeggioArrowUp =
#(define-music-function () ()
  #{
    \revert Arpeggio.stencil
    \revert Arpeggio.X-extent
    \override Arpeggio.arpeggio-direction = #UP
    \override Arpeggio.stencil = #ekm-arpeggio
  #})

arpeggioArrowDown =
#(define-music-function () ()
  #{
    \revert Arpeggio.stencil
    \revert Arpeggio.X-extent
    \override Arpeggio.arpeggio-direction = #DOWN
    \override Arpeggio.stencil = #ekm-arpeggio
  #})

arpeggioNormal =
#(define-music-function () ()
  #{
    \revert Arpeggio.stencil
    \revert Arpeggio.X-extent
    \revert Arpeggio.arpeggio-direction
    \revert Arpeggio.dash-definition
    \override Arpeggio.stencil = #ekm-arpeggio
  #})


%% Ottavation

#(define-markup-command (ekm-ottavation layout props def)
  (string?)
  (interpret-markup layout props
    (make-ekm-def-markup 'ottava def)))

#(define-public (ekm-ottavation style)
  (append-map (lambda (e)
    (list
      (cons (car e) (make-ekm-def-markup 'ottava (ekm:sym (cdr e) UP)))
      (cons (- (car e)) (make-ekm-def-markup 'ottava (ekm:sym (cdr e) DOWN)))))
    (ekm:asstl 'ottavation style)))


%% Tuplet number

#(define (ekm-tuplet-num num grob prop)
  (make-ekm-number-markup
    'tuplet
    (or num (ly:event-property (event-cause grob) prop))))

#(define (ekm-tuplet-frac grob tail)
  (let ((sp (make-hspace-markup (ly:grob-property grob 'word-space 0.2))))
    (cons* sp (ekm:assid 'tuplet ":") sp tail)))

#(define-public ((ekm-tuplet-number num denom) grob)
  (make-ekm-concat-markup (cons*
    (ekm-tuplet-num num grob 'denominator)
    (if (eqv? 0 denom)
      '()
      (ekm-tuplet-frac grob
        (list (ekm-tuplet-num denom grob 'numerator)))))))

#(define-markup-command (ekm-tuplet-note layout props dur)
  (ly:duration?)
  (interpret-markup layout props
   (make-fontsize-markup -5
    (make-override-markup '(style . metronome)
      (make-ekm-note-by-number-markup
        (ly:duration-log dur)
        (ly:duration-dot-count dur)
        UP)))))

#(define-public (ekm-tuplet-number::calc-denominator-text grob)
  ((ekm-tuplet-number #f 0) grob))

#(define-public (ekm-tuplet-number::calc-fraction-text grob)
  ((ekm-tuplet-number #f #f) grob))

#(define-public ((ekm-tuplet-number::non-default-tuplet-denominator-text num) grob)
  ((ekm-tuplet-number num 0) grob))

#(define-public ((ekm-tuplet-number::non-default-tuplet-fraction-text num denom) grob)
  ((ekm-tuplet-number num denom) grob))

#(define-public ((ekm-tuplet-number::append-note-wrapper fmt dur) grob)
  (let ((num (and fmt (fmt grob)))
        (note (make-ekm-tuplet-note-markup dur)))
    (if num (make-line-markup (list num note)) note)))

#(define-public ((ekm-tuplet-number::non-default-fraction-with-notes
           num numdur denom denomdur) grob)
  (make-ekm-concat-markup (cons*
    (ekm-tuplet-num num grob 'denominator)
    (make-ekm-tuplet-note-markup numdur)
    (ekm-tuplet-frac grob
      (list
        (ekm-tuplet-num denom grob 'numerator)
        (make-ekm-tuplet-note-markup denomdur))))))

#(define-public ((ekm-tuplet-number::fraction-with-notes
           numdur denomdur) grob)
  ((ekm-tuplet-number::non-default-fraction-with-notes
    #f numdur #f denomdur) grob))


%% Fingering

#(define-markup-command (ekm-finger layout props def)
  (string?)
  (let ((def (ekm:def-prefix def)))
   (stack-stencil-line 0
    (interpret-markup-list layout props
     (ekm:tokens
      'fingering
      (if (car def) 'fingering-italic 'fingering)
      (ekm:mv (car def))
      #f
      (cdr def))))))

#(define ((ekm-fingering size) grob)
  (let ((def (ly:grob-property grob 'text))
        (ekm (ekm? grob)))
   (if (and (string? def)
             (or ekm (string=? "th" def)))
    (grob-interpret-markup grob
      (if ekm
        (make-fontsize-markup size
          (make-ekm-finger-markup def))
        #{ \markup \scale #(cons (magstep size) (magstep size))
                   \musicglyph "scripts.thumb" #}))
    (ly:text-interface::print grob))))

thumb =
#(define-event-function () ()
  (make-music 'FingeringEvent
   'text "th"
   'tweaks `((stencil . ,(ekm-fingering 5)))))

ekmPlayWith =
#(define-music-function (hand start music)
  (ly:dir? number? ly:music?)
  (let ((start (< start 0)))
  #{
    \set fingeringOrientations = #(if start '(left) '(right))
    \override Fingering.padding = #0.2
    #(music-map
      (lambda (m)
        (if (music-is-of-type? m 'note-event)
          (begin
            (ly:music-set-property! m 'articulations
              (cons
                (make-music 'FingeringEvent 'text
                  (if (= LEFT hand)
                    (if start "L" "LE")
                    (if start "R" "RE")))
                (ly:music-property m 'articulations)))
            (make-music 'EventChord
              'elements (list m)))
          m))
      music)
    \revert Fingering.padding
    \unset fingeringOrientations
  #}))


%% String number

#(define (ekm-string-fall-back arg)
  (make-fontsize-markup -3
  (make-override-markup '(circle-padding . 0.1)
  (make-circle-markup arg))))

#(define-markup-command (ekm-string-number layout props txt)
  (number-or-string?)
  #:properties
   ((size 0))
  (let ((num (if (number? txt) txt (string->number txt 10))))
    (interpret-markup layout props
      (if num
       (make-fontsize-markup size
        (make-ekm-number-markup 'string (round num)))
       (make-italic-markup (make-ekm-lily-markup 'default txt))))))

#(define (ekm-stringnumber grob)
  (if (ekm? grob)
   (grob-interpret-markup grob
    (make-override-markup '(size . 2)
     (make-ekm-string-number-markup
       (ly:grob-property grob 'text))))
   (if (eq? 'arabic (ly:grob-property grob 'number-type))
    (print-circled-text-callback grob)
    (ly:text-interface::print grob))))

romanStringNumbers = {
  \override StringNumber.number-type = #'roman-upper
  \override StringNumber.font-encoding = #'latin1
  \override StringNumber.font-shape = #'italic
  \override StringNumber.stencil = #ekm-stringnumber
}
arabicStringNumbers = {
  \revert StringNumber.number-type
  \revert StringNumber.font-encoding
  \revert StringNumber.font-shape
}


%% Piano pedal

#(define-markup-command (ekm-piano-pedal layout props def)
  (string?)
  (interpret-markup layout props
    (make-ekm-def-markup 'pedal def)))

#(define (ekm-pedal grob)
  (grob-interpret-markup grob
    (make-ekm-piano-pedal-markup (ly:grob-property grob 'text))))


%% Harp pedal

#(define-markup-command (ekm-harp-pedal layout props def)
  (string?)
  (let* ((p (ekm:tokens 'harp 'default #f #t def))
         (l (length (car p)))
         (d (fold (lambda (k i r) (if (string=? "|" k) (cons* i r) r))
                  '() (car p) (iota l)))
         (l (- l (length d))))
    (if (not (= 7 l))
      (ly:warning "Harp pedal diagram contains ~a pedals rather than the usual 7." l))
    (if (null? d)
      (ly:warning "Harp pedal diagram does not contain a divider (usually one after third pedal).")
    (if (not (equal? '(3) d))
      (ly:warning "Harp pedal diagram contains dividers at positions ~a (usually one after third pedal)."
        (reverse d))))
    (stack-stencil-line 0
      (interpret-markup-list layout props (cdr p)))))

#(define-markup-command (ekm-harp-change layout props txt y)
  (ekm-extext? number?)
  (interpret-markup layout props
    (markup
      #:combine
        #:ekm-text txt
        #:override '(x-padding . -0.6)
        #:override '(y-padding . -0.1)
        #:translate-scaled (cons 0 y)
        #:ellipse #:transparent #:ekm-text (assoc-ref (ekm:assid 'harp #f) "-"))))


%% Fret diagram

#(define-markup-command (ekm-fret-diagram-terse layout props def)
  (string?)
  #:properties ((fret-diagram-details '()))
  (let* ((defl (string-split def #\x3B))
         (cnt (1- (max 4 (min 7 (length defl)))))
         (tab (ekm:assid 'fret #f))
         (board (ekm:text layout props (ekm:sym (assoc-ref tab cnt)
                  (ekm:mv (> (or (assq-ref fret-diagram-details 'top-fret-thickness) 3) 1)))))
         (finger (or (assq-ref fret-diagram-details 'finger-code) #t))
         (finger (if (eq? 'none finger) #f
                  (or (assq-ref fret-diagram-details 'finger-style) 'sans)))
         (thick (ly:output-def-lookup layout 'line-thickness))
         (w (/ (- (ekm-extent board X) 0.064) (1- cnt)))
         (h (ly:stencil-extent board Y))
         (ynum (- (car h) 0.5))
         (h (/ (- (cdr h) 0.064) 4))
         (ymark (+ (* h 4) 0.44 0.1))
         (bow-beg #f)
         (bow-end #f)
         (i 0)
         (dl (map (lambda (d)
              (let* ((pos (string-split d #\-))
                     (num (if (> (length pos) 1) (string->number (second pos)) #f))
                     (x (+ (* w i) 0.032)))
                (set! i (1+ i))
                (if (<= i cnt)
                  (let ((mark (assoc-ref tab (car pos))))
                    (if mark
                      (list mark x ymark #f)
                      (let ((y (+ (* h (- 4 (max 1 (min 4
                                 (or (string->number (car pos)) 1))))) 0.44)))
                        (if (> (length pos) 2)
                          (cond
                            ((string=? "(" (third pos)) (set! bow-beg (cons x y)))
                            ((string=? ")" (third pos)) (set! bow-end (cons x y)))))
                        (list (assoc-ref tab ".") x y (if num (max 1 (min 9 num)) #f)))))
                  #f)))
              defl)))
    (fold
      (lambda (d sil)
        (if d
          (ly:stencil-add
            sil
            (ly:stencil-translate
              (ekm:char layout props (car d))
              (cons (second d) (third d)))
            (if (and finger (fourth d))
              (ly:stencil-translate
                (centered-stencil
                  (interpret-markup layout props
                    (make-fontsize-markup -7
                      (make-ekm-number-markup finger (fourth d)))))
                (cons (second d) ynum))
              point-stencil))
          sil))
      (if (and bow-beg bow-end)
        (ly:stencil-add
          (make-bow-stencil bow-beg bow-end thick 0.5 0.3 1)
          board)
        board)
      dl)))


%% Accordion register

#(define-markup-command (ekm-accordion layout props name)
  (string?)
  #:properties ((font-size 0))
  (let* ((i (string-index name #\space))
         (style (if (and i (< 0 i)) (string->symbol (string-take name i)) 'd))
         (key (if (and i (< 0 i)) (string-drop name (1+ i)) name))
         (d (ekm:asst 'accordion style key #f)))
    (if (ekm-cp? d)
      (ekm-center CX (ekm:char layout props d))
      (let* ((reg (ekm:text layout props (car d)))
             (dot (ekm-center CXY (ekm:text layout props
                    (ekm:asstl 'accordion 'dot))))
             (sz (/ (magstep font-size) 100))
             (w (* sz (ekm-extent reg X)))
             (h (* sz (ekm-extent reg Y))))
        (ly:stencil-aligned-to
          (fold
            (lambda (p sil)
              (ly:stencil-add sil
                (ly:stencil-translate dot (cons (* w (car p)) (* h (cdr p))))))
            reg
            (cdr d))
          X CENTER)))))

ekmAccordion =
#(define-music-function (name)
  (string?)
  (make-event-chord (list
    (make-music 'TextScriptEvent
      'direction 1
      'text (make-ekm-accordion-markup name)))))


%% Accordion ricochet

ekmRicochet =
#(define-music-function (num)
  (integer?)
  (make-articulation 'accent
    'tweaks `((details . ((text . ,(ekm:assid 'script (format #f "ricochet~d" num))))))))

ekmStemRicochet =
#(define-music-function (num music)
  (integer? ly:music?)
  #{
    \override Stem.stencil = #(ekm-stem (format #f "ricochet~d" num))
    $music
    \revert Stem.stencil
  #})


%% Fall / Doit

#(define (ekm-assb grob style dir)
  (let* ((log (ly:grob-property (ly:grob-parent grob X) 'duration-log 2))
         (sym (ekm:asst 'brass style (max log 0) dir)))
    (if (pair? sym) sym (cons sym #f))))

ekmBendAfter =
#(define-event-function (style dir)
  (symbol? ly:dir?)
  (make-music 'BendAfterEvent
    'delta-step dir
    'tweaks
    `((springs-and-rods .
        ,ly:spanner::set-spacing-rods)
      (minimum-length .
        ,(lambda (grob)
          (let* ((sym (ekm-assb grob style dir))
                 (w (interval-length (ly:grob-property (ly:grob-parent grob X) 'X-extent)))
                 (mk (make-ekm-text-markup (car sym))))
            (+ 0.6 w (ekm-dim grob mk X)))))
      (stencil .
        ,(lambda (grob)
          (let* ((sym (ekm-assb grob style dir))
                 (w (interval-length (ly:grob-property (ly:grob-parent grob X) 'X-extent)))
                 (mk (make-ekm-text-markup (car sym))))
            (grob-interpret-markup grob
              (make-translate-markup
                (cons (+ w 0.2) 0)
                (if (cdr sym) (make-general-align-markup Y UP mk) mk)))))))))


%% Figured bass

#(define (ekm-fbass fig ev ctx)
  (let* ((alt (ly:event-property ev 'alteration #f))
         (alt (and alt (ekm:assid 'fbass-acc alt)))
         (aug (and (ly:event-property ev 'augmented #f) "\\+"))
         (dim (and (ly:event-property ev 'diminished #f) "/"))
         (augs (and (ly:event-property ev 'augmented-slash #f) "\\\\"))
         (adir (ly:context-property ctx 'figuredBassAlterationDirection LEFT))
         (pdir (ly:context-property ctx 'figuredBassPlusDirection LEFT))
         (pre (if (number? fig)
                (ekm:assid 'fbass
                  (string-append (number->string fig) (or aug dim augs "")))
                #f))
         (pfx (list
                (if (and aug (= LEFT pdir) (not pre)) (ekm:assid 'fbass aug) 0)
                (if (and alt (= LEFT adir)) alt 0)))
         (sfx (list
                (if (and alt (= RIGHT adir)) alt 0)
                (if (and aug (= RIGHT pdir) (not pre)) (ekm:assid 'fbass aug) 0)))
         (sil (if pre
                (make-ekm-ctext-markup CX pre)
              (if (number? fig)
                (let ((num (make-center-align-markup
                        (make-ekm-number-markup 'fbass fig))))
                  (if (or dim augs)
                    (make-combine-markup num
                      (make-ekm-ctext-markup CX
                        (ekm:assid 'fbass (or dim augs))))
                  num))
              #f))))
    (make-translate-scaled-markup '(0.5 . 0)
      (if sil
        (make-put-adjacent-markup X RIGHT
        (make-put-adjacent-markup X LEFT
          sil (make-ekm-concat-markup pfx))
              (make-ekm-concat-markup sfx))
        (make-center-align-markup
          (make-ekm-concat-markup (append pfx sfx)))))))


%% Lyrics

#(define ekm-lyric? (string->char-set "~_%"))

#(define (ekm-lyric-text grob)
  (let ((t (ly:grob-property grob 'text)))
    (grob-interpret-markup grob
      (if (string? t) (make-ekm-tied-lyric-markup t) t))))

#(define-markup-command (ekm-tied-lyric layout props str)
  (string?)
  (interpret-markup layout props
    (let ((ls
      (let split ((l '(("" . #\x))) (i 0) (p #\x))
        (let* ((j (string-index str ekm-lyric? i))
               (pre (substring str i (or j (string-length str))))
               (ch (if j (string-ref str j) #\x))
               (k (if (and (eqv? #\~ ch) (eqv? #\~ p))
                    (cond
                      ((string-null? pre) (set-cdr! (car l) #\x) #\w)
                      ((= j (1+ i)) (set-cdr! (car l) #\n) #\n)
                      (else ch))
                    ch))
               (r (cons* (cons pre k) l)))
          (if (not j) r (split r (1+ j) ch))))))
      (let tie ((r "") (l (reverse ls)))
        (if (null? l) r
          (tie
            (make-concat-markup (list
              r
              (caar l)
              (make-ekm-text-markup (ekm:assid 'lyric (cdar l)))))
            (cdr l)))))))


%% Chord name

#(define (ekm:chord-set! text super)
  (if (list? text)
    (cond
      ((and (eq? fontsize-markup (car text))
            (equal? "\xB0" (third text)))
        (set-car! text super-markup)
        (set-cdr! text `((,ekm-text-markup ,(ekm:assid 'chord #\o UP)))))
      ((and (eq? super-markup (car text))
            (equal? "\xF8" (second text)))
        (set-car! text super-markup)
        (set-cdr! text `((,ekm-text-markup ,(ekm:assid 'chord #\h UP)))))
      ((and (eq? fontsize-markup (car text))
            (pair? (third text))
            (eq? triangle-markup (car (third text))))
        (set-cdr! text `(-2 (,ekm-text-markup ,(ekm:assid 'chord #\7 (ekm:mv super))))))
      ((equal? "+" (car text))
        (set-car! text `(,ekm-text-markup ,(ekm:assid 'chord #\+ (ekm:mv super)))))
      ((equal? "-" (car text))
        (set-car! text `(,ekm-text-markup ,(ekm:assid 'chord #\- (ekm:mv super)))))
      (else
        (for-each (lambda (t)
          (ekm:chord-set! t (or super (eq? super-markup (car text)))))
          text)))))


%% Analytics

#(define-markup-command (ekm-analytics layout props def)
  (string?)
  (interpret-markup layout props
    (make-ekm-def-markup 'analytics def)))


%% Function theory

#(define ekm-func-sep (string->char-set ",^"))
#(define ekm-func-paren (string->char-set "()[]{}"))
#(define-public ekm:func-size -4)

#(define (ekm:func? x)
  (or (boolean? x) (string? x) (pair? x)))

#(define (ekm-func layout props size def)
  (interpret-markup layout props
    (make-fontsize-markup size
    (make-ekm-def-markup 'func def))))

#(define-markup-command (ekm-func layout props def)
  (string?)
  #:properties ((font-size 0)
                (func-size -6)
                (func-skip 1.6)
                (func-raise 1.5)
                (func-space 0.3))
  (let* ((mag (magstep font-size))
         (skip (* mag func-skip))
         (space (* mag func-space))
         (lpar (eqv? 0 (string-index def ekm-func-paren)))
         (mdef (if lpar (string-drop def 1) def))
         (len (1- (string-length mdef)))
         (rpar (eqv? len (string-rindex mdef ekm-func-paren)))
         (mdef (if rpar (string-drop-right mdef 1) mdef))
         (xtra (string-split mdef #\^))
         (bas (string-split (car xtra) #\,))
         (sil (ekm-func layout props 0 (car bas)))
         (mid (cons (/ (interval-length (ly:stencil-extent sil X)) 2) 0))
         (sxtra (stack-lines UP 0.0 skip
                  (map (lambda (el) (ekm-func layout props func-size el))
                       (cdr xtra))))
         (sbas (if (< 1 (length bas))
                 (ekm-func layout props func-size (second bas)) '()))
         (ssop (if (< 2 (length bas))
                 (ekm-func layout props func-size (third bas)) '()))
         (sil (if (null? sbas)
                sil
                (stack-lines DOWN (/ skip 6) skip (list
                  sil
                  (ly:stencil-translate
                    (ly:stencil-aligned-to sbas X CENTER) mid)))))
         (sil (if (null? ssop)
                sil
                (stack-lines UP (/ skip 6) skip (list
                  sil
                  (ly:stencil-translate
                    (ly:stencil-aligned-to ssop X CENTER) mid)))))
         (sil (if (null? sxtra)
                sil
                (ly:stencil-combine-at-edge sil X RIGHT
                  (ly:stencil-translate
                    (ly:stencil-aligned-to sxtra Y DOWN)
                    (cons 0 (* mag func-raise)))
                  space)))
         (sil (if lpar
                (ly:stencil-combine-at-edge sil X LEFT
                  (ekm-func layout props 0 (string-take def 1))
                  space)
                sil))
         (sil (if rpar
                (ly:stencil-combine-at-edge sil X RIGHT
                  (ekm-func layout props 0 (string-take-right def 1))
                  space)
                sil)))
    sil))

#(define-markup-command (ekm-func-column layout props pivot arg1 arg2)
  (boolean? string-or-pair? ekm:func?)
  #:properties
   ((font-size 0)
    (y-padding 1.6))

  (define (func arg dir)
   (if dir
    (make-override-markup '(func-raise . 0) (make-ekm-func-markup arg))
    (make-ekm-func-markup arg)))

  (define (line arg dir)
   (let ((sil
          (interpret-markup layout props
           (make-line-markup
            (map (lambda (a)
             (let ((i (string-index a #\:)))
              (if i
               (make-concat-markup (list
                 (make-fontsize-markup (- ekm:func-size)
                  (make-ekm-lily-markup 'sans (string-take a (1+ i))))
                 (make-ekm-hspace-markup 0.7)
                 (func (string-drop a (1+ i)) dir)))
               (func a dir))))
            (if (string? arg) (list arg) arg))))))
    (if dir
     (ly:stencil-aligned-to (ly:stencil-aligned-to
      sil
      X CENTER) Y (* dir y-padding))
     sil)))

  (let ((arg1 (line arg1 (and arg2 DOWN)))
        (arg2 (and arg2 (line arg2 UP))))
   (if arg2
    (let* ((pad (* y-padding (magstep font-size)))
           (w (interval-union (ly:stencil-extent arg1 X) (ly:stencil-extent arg2 X)))
           (pivot
            (if pivot
             (ly:stencil-aligned-to
              (interpret-markup layout props
               (make-ekm-segment-bar-markup
                (ekm:asstl 'func 'pivot)
                (+ (* 2 pad) (interval-length w)) X))
              X CENTER)
             empty-stencil)))
     (ly:stencil-translate
      (ly:stencil-add arg1 pivot arg2)
      (cons (- (car w)) (* 0.5 pad))))
    arg1)))

#(define-markup-command (ekm-func-pivot layout props dir)
  (ly:dir?)
  #:properties ((font-size 0))
  (let ((h (* 4.5 (magstep font-size))))
   (interpret-markup layout props
    (make-filled-box-markup
     '(0 . 0.3)
     (if (< dir 0) (cons (- h) 0.15) (cons -0.15 h))
     0))))

ekmFuncInsert =
#(define-music-function (mk)
  (markup?)
  (if (ly:version? < '(2 27))
    #{
      \once \override StanzaNumber.padding = #0.5
      \set stanza = #mk
    #} #{
      \once \override StanzaNumber.extra-spacing-width = #'(-0.2 . 0.2)
      \once \override StanzaNumber.padding = #0.3
      \stanza #mk
    #}))

ekmFunc =
#(define-music-function (def)
  (string?)
  (let* ((padding 1.6)
         (pivot-padding (* padding (magstep ekm:func-size)))
         (sfx (if (string-null? def) #f
               (string-ref (string-take-right def 1) 0)))
         (def (case sfx
               ((#\- #\~ #\. #\+ #\* #\!) (string-drop-right def 1))
               (else def)))
         (def (string-split def #\|))
         (func (lambda (pivot def)
                (make-override-markup `(font-size . ,ekm:func-size)
                 (make-ekm-func-column-markup pivot
                  (first def) (if (null? (cdr def)) #f (second def)))))))
   (case sfx
    ((#\-)
     (let* ((i (string-index (car def) ekm-func-sep))
            (mk (make-override-markup `(font-size . ,ekm:func-size)
                 (make-ekm-def-markup 'func
                  (if i (substring (car def) 0 i) (car def))))))
      #{
        \once \override TextSpanner.direction = #DOWN
        \once \override TextSpanner.style = #'line
        \once \override TextSpanner.outside-staff-priority = ##f

        \once \override TextSpanner.thickness =
         #(* 2.5 (magstep ekm:func-size))

        \once \override TextSpanner.padding =
         #(lambda (grob)
           (* (ekm-dim grob mk Y) -0.4))

        \once \override TextSpanner.bound-details =
         #(lambda (grob)
          `((left .
             ((Y . 0)
              (padding .
               ,(+ (* (ekm-dim grob mk X)
                      (if (string-index (car def) #\^) 0.55 0.8))
                   0.3))
              (attach-dir . ,LEFT)))
            (left-broken .
             ((end-on-note . #t)))
            (right .
             ((Y . 0)
              (padding . 0)
              (attach-dir . ,RIGHT)))))

        \lyricmode { #(func #f def) }
        \startTextSpan
      #}))
    ((#\~) #{
      \once \override TextSpanner.direction = #DOWN
      \once \override TextSpanner.style = #'line
      \once \override TextSpanner.outside-staff-priority = ##f

      \once \override TextSpanner.bound-details =
       #(lambda (grob)
        `((left .
           ((Y . 0)
            (padding .
             ,(- (* -0.5 (ekm-dim grob (func #f def) X)) pivot-padding))
            (attach-dir . ,LEFT)))
          (right .
           ((Y . 0)
            (padding . ,(- pivot-padding))
            (attach-dir . ,RIGHT)))))

      \once \override TextSpanner.X-offset =
       #(lambda (grob)
         (* -0.5 (+ (ekm-dim grob (func #f def) X) pivot-padding)))

      \once \override TextSpanner.Y-offset =
       #(* 0.5 pivot-padding)

      \once \override TextSpanner.stencil =
       #(lambda (grob)
         (grob-interpret-markup grob
          (make-override-markup `(font-size . ,ekm:func-size)
           (make-ekm-segment-bar-markup
            (ekm:asstl 'func 'pivot)
            (ekm-extent (ly:line-spanner::print grob) X)
            X))))

      \lyricmode { #(func #f def) }
      \startTextSpan
    #})
    ((#\.) #{
      \lyricmode { #(func #f def) }
      \stopTextSpan
    #})
    ((#\+) #{
      \ekmFuncInsert #(make-override-markup `(padding . ,padding) (func #f def))
    #})
    ((#\*) #{
      \ekmFuncInsert #(make-ekm-func-markup (car def))
    #})
    ((#\!) #{
      \lyricmode { #(func #t def) }
    #})
    (else #{
      \lyricmode { #(func #f def) }
    #}))))

ekmFuncList =
#(define-music-function (defs)
  (cheap-list?)
  (fold
    (lambda (def music) #{ $music \ekmFunc #def #})
    #{ #}
    defs))


%% Arrow / Beater

#(define-markup-command (ekm-arrow layout props style orient)
  (symbol? number?)
  (interpret-markup layout props
    (make-ekm-orient-markup 'arrow style orient)))

#(define-markup-command (ekm-arrow-head layout props axis dir filled)
  (integer? ly:dir? boolean?)
  (interpret-markup layout props
    (make-ekm-orient-markup 'arrow (if filled 'black-head 'open-head) (+ axis dir))))

#(define-markup-command (ekm-beater layout props style orient)
  (symbol? number?)
  (interpret-markup layout props
    (make-ekm-orient-markup 'beater style orient)))


%% Electronic music symbol

#(define (ekm-control style level fmt)
  (let* ((lv (inexact->exact (min 100
              (if (negative? level) (* (exp (* level 0.05 (log 10))) 100) level))))
         (sub (ekm:asst 'level style -1 #f))
         (pre (if (pair? sub)
                (ekm:asst 'level style (round lv) #f)
                (ekm:asslim 'level style (* (round (/ lv sub)) sub) #f))))
    (list
      (make-ekm-text-markup (or pre (car sub)))
      (if pre #f (make-ekm-text-markup (cdr sub)))
      lv
      (format #f (or fmt (if (negative? level) "~adB" "~a%")) level))))

#(define-markup-command (ekm-fader layout props level orient)
  (number? boolean-or-number?)
  #:properties ((label-format))
  (let ((cl (ekm-control 'fader level label-format)))
    (interpret-markup layout props
      (make-ekm-label-markup orient
        (fourth cl)
        (if (second cl)
          (make-stencil-markup
            (let* ((ctrl (interpret-markup layout props (first cl)))
                   (thumb (interpret-markup layout props (second cl)))
                   (y (ly:stencil-extent thumb Y))
                   (y (- (ekm-extent ctrl Y) (interval-length y) (* 2 (car y)))))
              (stack-stencil-line 0 (list
                ctrl
                (ly:stencil-translate thumb (cons 0 (* y (third cl) 1/100)))
                (ly:make-stencil ""
                  (interval-scale (ly:stencil-extent ctrl X) 2)
                  '(0 . 0))))))
          (first cl))))))

#(define-markup-command (ekm-midi layout props level orient)
  ;; Assumes the original thumb pointing upward = 50%, whole range = 270 deg
  (number? boolean-or-number?)
  #:properties ((label-format))
  (let ((cl (ekm-control 'midi level label-format)))
    (interpret-markup layout props
      (make-ekm-label-markup orient
        (fourth cl)
        (if (second cl)
          (make-stencil-markup
            (let* ((ctrl (interpret-markup layout props (first cl)))
                   (thumb (interpret-markup layout props (second cl)))
                   (ext (ly:stencil-extent thumb Y)))
              (ly:stencil-add
                ctrl
                (ly:stencil-translate
                  (ly:stencil-rotate
                    thumb
                    (* 27/10 (- 50 (third cl)))
                    -1 (- (/ (+ (cdr ext) (car ext)) (interval-length ext))))
                  (cons
                    (* 1/2 (ekm-extent ctrl X))
                    (* 1/2 (ekm-extent ctrl Y)))))))
          (first cl))))))


%% Other symbol

#(define-markup-command (ekm-fermata layout props style)
  (symbol?)
  #:properties ((direction UP))
  (let ((val (or (ekm:assid 'script (string-append "d" (symbol->string style) "fermata"))
                 (ekm:assid 'script "dfermata"))))
    (ekm:text layout props (ekm:sym val direction))))

#(define-markup-command (ekm-misc layout props key dir)
  (symbol? ly:dir?)
  (ekm:text layout props (or (ekm:assid 'misc key dir) 0)))

#(define-markup-command (ekm-eyeglasses layout props dir)
  (ly:dir?)
  (ekm:text layout props (ekm:assid 'misc 'eyeglasses dir)))

#(define-markup-command (ekm-metronome layout props count)
  (integer?)
  #:properties ((word-space))
  (ly:stencil-aligned-to
    (stack-stencil-line word-space
      (make-list count
        (ekm:text layout (cons '((font-size . -3)) props)
          (ekm:assid 'misc 'metronome))))
    X CENTER))

ekmMetronome =
#(define-music-function (music)
  (ly:music?)
  (for-some-music
    (lambda (m)
      (let* ((mom (ly:music-length m))
             (count (ceiling
                      (* (ly:moment-main-numerator mom)
                         (/ 4 (ly:moment-main-denominator mom))))))
        (if (music-is-of-type? m 'multi-measure-rest)
          (begin
            (ly:music-set-property!
              m 'articulations
              (cons
                (make-music
                  'MultiMeasureTextEvent
                  'direction UP
                  'text (markup #:ekm-metronome count))
                (ly:music-property m 'articulations)))
            #t)
        (if (or (music-is-of-type? m 'note-event)
                (music-is-of-type? m 'rest-event)
                (music-is-of-type? m 'event-chord))
          (begin
            (set! m #{
              #m - \tweak parent-alignment-X #CENTER
                 - \tweak extra-spacing-width #'(-0.8 . 0.8)
                 % - \tweak extra-spacing-height #'(-inf.0 . +inf.0)
                 ^ \markup \ekm-metronome #count
              #})
            #t)
        #f))))
    music)
  music)

#(define (ekm-scale-fall-back arg)
  (make-general-align-markup Y DOWN
  (make-fontsize-markup 4.5
  (make-override-markup '(baseline-skip . 1.2)
  (make-center-column-markup
   (list (make-sans-markup "⌃") arg))))))


%% Types table

#(define ekm:types `(
  (notehead
  (default
    (-1 . #xE0A0)
    (0 . #xE0A2)
    (1 . #xE0A3)
    (2 . #xE0A4))
  (harmonic
    (2 . #xE0D9))
  (harmonic-black
    (-1 . #xE0DC)
    (0 . #xE0DC)
    (1 . #xE0DB))
  (harmonic-white
    (-1 . #xE0DE)
    (0 . #xE0DE)
    (1 . #xE0DD))
  (harmonic-mixed
    (-1 . #xE0D7)
    (0 . #xE0D8)
    (1 . #xE0D9)
    (2 . #xE0DB))
  (harmonic-wide
    (-1 . #xE0D7)
    (0 . #xE0D8)
    (1 . #xE0DA)
    (2 . #xE0DC))
  (diamond
    (-1 . #xE0DF)
    (0 . #xE0E0)
    (1 . #xE0E1)
    (2 . #xE0E2))
  (cross
    (-1 . #xE0A6)
    (0 . #xE0A7)
    (1 . #xE0A8)
    (2 . #xE0A9))
  (plus
    (-1 . #xE0AC)
    (0 . #xE0AD)
    (1 . #xE0AE)
    (2 . #xE0AF))
  (xcircle
    (-1 . #xE0B0)
    (0 . #xE0B1)
    (1 . #xE0B2)
    (2 . #xE0B3))
  (withx
    (-1 . #xE0B4)
    (0 . #xE0B5)
    (1 . #xE0B6)
    (2 . #xE0B7))
  (slashed
    (-1 . #xE0D5)
    (0 . #xE0D3)
    (1 . #xE0D1)
    (2 . #xE0CF))
  (backslashed
    (-1 . #xE0D6)
    (0 . #xE0D4)
    (1 . #xE0D2)
    (2 . #xE0D0))
  (slash
    (-1 . #xE10A)
    (0 . #xE102)
    (1 . #xE103)
    (2 . #xE101))
  (slash-muted
    (-1 . #xE109)
    (0 . #xE109)
    (1 . #xE109)
    (2 . #xE108))
  (circled
    (-1 . #xE0E7)
    (0 . #xE0E6)
    (1 . #xE0E5)
    (2 . #xE0E4))
  (circled-large
    (-1 . #xE0EB)
    (0 . #xE0EA)
    (1 . #xE0E9)
    (2 . #xE0E8))
  (triangle
    (-1 #xE0C3 . #xE0BA)
    (0  #xE0C4 . #xE0BB)
    (1  #xE0C5 . #xE0BC)
    (2  #xE0C7 . #xE0BE))
  (triangle-up
    (-1 . #xE0BA)
    (0 . #xE0BB)
    (1 . #xE0BC)
    (2 . #xE0BE))
  (triangle-down
    (-1 . #xE0C3)
    (0 . #xE0C4)
    (1 . #xE0C5)
    (2 . #xE0C7))
  (arrow
    (-1 #xE0F1 . #xE0ED)
    (0  #xE0F2 . #xE0EE)
    (1  #xE0F3 . #xE0EF)
    (2  #xE0F4 . #xE0F0))
  (arrow-up
    (-1 . #xE0ED)
    (0 . #xE0EE)
    (1 . #xE0EF)
    (2 . #xE0F0))
  (arrow-down
    (-1 . #xE0F1)
    (0 . #xE0F2)
    (1 . #xE0F3)
    (2 . #xE0F4))
  (round
    (0 . #xE114)
    (1 . #xE114)
    (2 . #xE113))
  (round-large
    (0 . #xE111)
    (1 . #xE111)
    (2 . #xE110))
  (round-dot
    (0 . #xE115)
    (1 . #xE115)
    (2 . #xE113))
  (round-dot-large
    (0 . #xE112)
    (1 . #xE112)
    (2 . #xE110))
  (round-slashed
    (0 . #xE119)
    (1 . #xE119)
    (2 . #xE118))
  (round-slashed-large
    (0 . #xE117)
    (1 . #xE117)
    (2 . #xE116))
  (square
    (0 . #xE0B8)
    (1 . #xE0B8)
    (2 . #xE0B9))
  (square-large
    (0 . #xE11B)
    (1 . #xE11B)
    (2 . #xE11A))
  (baroque
    (-1 . #xE0A1)
    (0 . #xE0A2)
    (1 . #xE0A3)
    (2 . #xE0A4))
  ;; shape noteheads
  (sol
    (-1 . #xECD0)
    (0 . #xE1B0)
    (1 . #xE1B0)
    (2 . #xE1B1))
  (solFunk
    (-1 . #xECD0)
    (0 . #xE1B0)
    (1 . #xE1B0)
    (2 . #xE1B1))
  (la
    (-1 . #xECD1)
    (0 . #xE1B2)
    (1 . #xE1B2)
    (2 . #xE1B3))
  (laWalker
    (-1 . #xECD1)
    (0 . #xE1B2)
    (1 . #xE1B2)
    (2 . #xE1B3))
  (laThin
    (-1 . #xECD1)
    (0 . #xE1B2)
    (1 . #xE1B2)
    (2 . #xE1B3))
  (laFunk
    (-1 . #xECD1)
    (0 . #xE1B2)
    (1 . #xE1B2)
    (2 . #xE1B3))
  (fa
    (-1 #xECD2 . #xECD3)
    (0  #xE1B4 . #xE1B6)
    (1  #xE1B4 . #xE1B6)
    (2  #xE1B5 . #xE1B7))
  (faThin
    (-1 #xECD2 . #xECD3)
    (0  #xE1B4 . #xE1B6)
    (1  #xE1B4 . #xE1B6)
    (2  #xE1B5 . #xE1B7))
  (faFunk
    (-1 #xECD2 . #xECD3)
    (0  #xE1B4 . #xE1B6)
    (1  #xE1B4 . #xE1B6)
    (2  #xE1B5 . #xE1B7))
  (faWalker
    (-1 #xECD2 . #xECD3)
    (0  #xE1B4 . #xE1B6)
    (1  #xE1B4 . #xE1B6)
    (2  #xE1B5 . #xE1B7))
  (mi
    (-1 . #xECD4)
    (0 . #xE1B8)
    (1 . #xE1B8)
    (2 . #xE1B9))
  (miThin
    (-1 . #xECD4)
    (0 . #xE1B8)
    (1 . #xE1B8)
    (2 . #xE1B9))
  (miFunk
    (-1 . #xECD4)
    (0 . #xE1B8)
    (1 . #xE1B8)
    (2 . #xE1B9))
  (miMirror
    (-1 . #xECD4)
    (0 . #xE1B8)
    (1 . #xE1B8)
    (2 . #xE1B9))
  (miWalker
    (-1 . #xECD4)
    (0 . #xE1B8)
    (1 . #xE1B8)
    (2 . #xE1B9))
  (do
    (-1 . #xECD5)
    (0 . #xE1BA)
    (1 . #xE1BA)
    (2 . #xE1BB))
  (re
    (-1 . #xECD6)
    (0 . #xE1BC)
    (1 . #xE1BC)
    (2 . #xE1BD))
  (ti
    (-1 . #xECD7)
    (0 . #xE1BE)
    (1 . #xE1BE)
    (2 . #xE1BF))
  (doWalker
    (-1 . #xECD8)
    (0 . #xE1C0)
    (1 . #xE1C0)
    (2 . #xE1C1))
  (reWalker
    (-1 . #xECD9)
    (0 . #xE1C2)
    (1 . #xE1C2)
    (2 . #xE1C3))
  (tiWalker
    (-1 . #xECDA)
    (0 . #xE1C4)
    (1 . #xE1C4)
    (2 . #xE1C5))
  (doFunk
    (-1 . #xECDB)
    (0 . #xE1C6)
    (1 . #xE1C6)
    (2 . #xE1C7))
  (reFunk
    (-1 . #xECDC)
    (0 . #xE1C8)
    (1 . #xE1C8)
    (2 . #xE1C9))
  (tiFunk
    (-1 . #xECDD)
    (0 . #xE1CA)
    (1 . #xE1CA)
    (2 . #xE1CB))
  ;; note name noteheads
  (doName
    (0 (#xE150 . #xE1AD))
    (1 (#xE158 . #xE1AE))
    (2 (#xE160 . #xE1AF)))
  (reName
    (0 (#xE151 . #xE1AD))
    (1 (#xE159 . #xE1AE))
    (2 (#xE161 . #xE1AF)))
  (miName
    (0 (#xE152 . #xE1AD))
    (1 (#xE15A . #xE1AE))
    (2 (#xE162 . #xE1AF)))
  (faName
    (0 (#xE153 . #xE1AD))
    (1 (#xE15B . #xE1AE))
    (2 (#xE163 . #xE1AF)))
  (soName
    (0 (#xE154 . #xE1AD))
    (1 (#xE15C . #xE1AE))
    (2 (#xE164 . #xE1AF)))
  (laName
    (0 (#xE155 . #xE1AD))
    (1 (#xE15D . #xE1AE))
    (2 (#xE165 . #xE1AF)))
  (siName
    (0 (#xE157 . #xE1AD))
    (1 (#xE15F . #xE1AE))
    (2 (#xE167 . #xE1AF)))
  (tiName
    (0 (#xE156 . #xE1AD))
    (1 (#xE15E . #xE1AE))
    (2 (#xE166 . #xE1AF)))
  )

  (flag
  (default
    (3  #xE241 . #xE240)
    (4  #xE243 . #xE242)
    (5  #xE245 . #xE244)
    (6  #xE247 . #xE246)
    (7  #xE249 . #xE248)
    (8  #xE24B . #xE24A)
    (9  #xE24D . #xE24C)
    (10 #xE24F . #xE24E))
  )

  (rest
  (default
    (-3 . #xE4E0)
    (-2 . #xE4E1)
    (-1 #xE4E2 . #xE4F3)
    (0 #xE4E3 . #xE4F4)
    (1 #xE4E4 . #xE4F5)
    (2 . #xE4E5)
    (3 . #xE4E6)
    (4 . #xE4E7)
    (5 . #xE4E8)
    (6 . #xE4E9)
    (7 . #xE4EA)
    (8 . #xE4EB)
    (9 . #xE4EC)
    (10 . #xE4ED))
  (classical
    (-3 . #xE4E0)
    (-2 . #xE4E1)
    (-1 #xE4E2 . #xE4F3)
    (0 #xE4E3 . #xE4F4)
    (1 #xE4E4 . #xE4F5)
    (2 . #xE4F2)
    (3 . #xE4E6)
    (4 . #xE4E7)
    (5 . #xE4E8)
    (6 . #xE4E9)
    (7 . #xE4EA)
    (8 . #xE4EB)
    (9 . #xE4EC)
    (10 . #xE4ED))
  (z
    (-3 . #xE4E0)
    (-2 . #xE4E1)
    (-1 #xE4E2 . #xE4F3)
    (0 #xE4E3 . #xE4F4)
    (1 #xE4E4 . #xE4F5)
    (2 . #xE4F6)
    (3 . #xE4E6)
    (4 . #xE4E7)
    (5 . #xE4E8)
    (6 . #xE4E9)
    (7 . #xE4EA)
    (8 . #xE4EB)
    (9 . #xE4EC)
    (10 . #xE4ED))
  )

  (dot
  (default #xE1E7 1.8 2.5)
  (short #xE1E7 1 1 2.2)
  (straight #xE1E7 1 1 2.0)
  (note #xE1E7 0.5)
  (metronome #xECB7 0.5)
  (note-short #xE1E7 -0.8 -0.8 0.6)
  (note-straight #xE1E7 -0.8 -0.8 0.5)
  (note-beamed #xE1E7 -1.3)
  (text #xE1FC 0)
  )

  (script (#t
  ("sforzato" #xE4A1 . #xE4A0) ; accent
  ("espr" #xED41 . #xED40)
  ("dmarcato" #xE4AD . #xE4AC)
  ("uportato" #xE4B3 . #xE4B2)
  ("dstaccatissimo" #xE4A7 . #xE4A6)
  ("staccato" #xE4A3 . #xE4A2)
  ("tenuto" #xE4A5 . #xE4A4)
  ("trill" . #xE566)
  ("prall" . #xE56C)
  ("mordent" . #xE56D)
  ("prallmordent" . #xE5BD)
  ("upprall" (#xE59A #xE59D #xE59D #xE59E))
  ("downprall" . #xE5C6)
  ("upmordent" . #xE5B8)
  ("downmordent" . #xE5C7)
  ("lineprall" . #xE5B2)
  ("prallprall" . #xE56E)
  ("pralldown" . #xE5C8)
  ("prallup" (#xE59D #xE59D #xE59D #xE5A4))
  ("turn" . #xE567)
  ("reverseturn" . #xE568)
  ("slashturn" . #xE569)
  ("haydnturn" . #xE56F)
  ("dupbow" #xE613 . #xE612)
  ("ddownbow" #xE611 . #xE610)
  ("upbow" . #xE612)
  ("downbow" . #xE610)
  ("flageolet" . #xE614)
  ("open" . #xE614)
  ("halfopen" . #xE615)
  ("snappizzicato" #xE630 . #xE631)
  ("stopped" . #xE633)
  ("upedalheel" . #xE661)
  ("pedalheelcircle" . #xE663)
  ("dpedaltoe" . #xE665)
  ("dpedalheel" . #xE662)
  ("upedaltoe" . #xE664)
  ("dfermata" #xE4C1 . #xE4C0)
  ("dshortfermata" #xE4C5 . #xE4C4)
  ("dlongfermata" #xE4C7 . #xE4C6)
  ("dveryshortfermata" #xE4C3 . #xE4C2)
  ("dverylongfermata" #xE4C9 . #xE4C8)
  ("dhenzeshortfermata" #xE4CD . #xE4CC)
  ("dhenzelongfermata" #xE4CB . #xE4CA)
  ("lcomma" #xE4CE)
  ("segno" . #xE047)
  ("coda" . #xE048)
  ("varcoda" . #xE049)
  ("ricochet2" . #xE8CD)
  ("ricochet3" . #xE8CE)
  ("ricochet4" . #xE8CF)
  ("ricochet5" . #xE8D0)
  ("ricochet6" . #xE8D1)
  ))

  (clef (#t
  ("clefs.G" (#xE050 (,CENTER ,UP 0 0) . (,CENTER ,DOWN 0.36 0)) . #xE07A)
  ("_clefs.G_-8_default" #xE052 . #f)
  ("_clefs.G_-8_parenthesized" #xE057 . #f)
  ("_clefs.G_8_default" #xE053 . #f)
  ("_clefs.G_-15_default" #xE051 . #f)
  ("_clefs.G_15_default" #xE054 . #f)
  ("_clefs.G_-1_liga" (#xE058 (,RIGHT ,DOWN 0 0)) . #f)
  ("_clefs.G_1_liga" (#xE059 (,LEFT ,DOWN 0.44 -0.25)) . #f)
  ("clefs.F" (#xE062 (,CENTER ,UP -0.3 0) . (,CENTER ,DOWN -0.2 0)) . #xE07C)
  ("_clefs.F_-8_default" #xE064 . #f)
  ("_clefs.F_8_default" #xE065 . #f)
  ("_clefs.F_-15_default" #xE063 . #f)
  ("_clefs.F_15_default" #xE066 . #f)
  ("clefs.C" #xE05C . #xE07B)
  ("_clefs.C_-8_default" #xE05D . #f)
  ("clefs.GG" (#xE055 (,CENTER ,UP -0.05 0) . (,CENTER ,DOWN 0.18 0)) . #f)
  ("clefs.tenorG" (#xE056 (,CENTER ,UP -0.25 0) . (,CENTER ,DOWN 0.07 0)) . #f)
  ("clefs.varC" #xE05C . #xE07B)
  ("clefs.percussion" #xE069 . #f)
  ("clefs.varpercussion" #xE06A . #f)
  ("semipitched" #xE06B . #f)
  ("varsemipitched" #xE06C . #f)
  ("indiandrum" #xED70 . #f)
  ("clefs.tab" #xE06D . #xE06E)
  ("4stringtab" #xE06E . #f)
  ("bridge" #xE078 . #f)
  ("accordion" #xE079 . #f)
  ("clefs.neomensural.c" #xE060 . #f)
  ("_clefs.G_-1_arrow" (#xE05B (,RIGHT ,UP 0.3 0.16)) . #f)
  ("_clefs.G_1_arrow" (#xE05A (,LEFT ,DOWN 0.08 -0.18)) . #f)
  ("_clefs.F_-1_arrow" (#xE068 (,CENTER ,UP -0.22 0)) . #f)
  ("_clefs.F_1_arrow" (#xE067 (,CENTER ,DOWN -0.22 0)) . #f)
  ("_clefs.C_-1_arrow" (#xE05F (,CENTER ,UP -0.84 0)) . #f)
  ("_clefs.C_1_arrow" (#xE05E (,CENTER ,DOWN -0.76 0)) . #f)
  ("_clefs.G_0_schaeffer" #xE06F . #xE070)
  ("_clefs.F_0_schaeffer" #xE06F . #xE070)
  ))

  (number
  (default .
    ,make-ekm-lily-markup)
  (time .
    #xE080)
  (time-turned .
    #xECE0)
  (time-reversed .
    #xECF0)
  (tuplet .
    #xE880)
  (fingering .
    #(#xED10 #xED11 #xED12 #xED13 #xED14 #xED15 #xED24 #xED25 #xED26 #xED27))
  (fingering-italic .
    #xED80)
  (clef-modifier
    (8 . #xE07D)
    (15 . #xE07E)
    (ekm fingering-italic . ,identity))
  (fbass .
    #(#xEA50 #xEA51 #xEA52 #xEA54 #xEA55 #xEA57 #xEA5B #xEA5D #xEA60 #xEA61))
  (func .
    #xEA70)
  (string
    (0  . #xE833)
    (1  . #xE834)
    (2  . #xE835)
    (3  . #xE836)
    (4  . #xE837)
    (5  . #xE838)
    (6  . #xE839)
    (7  . #xE83A)
    (8  . #xE83B)
    (9  . #xE83C)
    (10 . #xE84A)
    (11 . #xE84B)
    (12 . #xE84C)
    (13 . #xE84D)
    (ekm sans . ,ekm-string-fall-back))
  (scale
    (1 . #xEF00)
    (2 . #xEF01)
    (3 . #xEF02)
    (4 . #xEF03)
    (5 . #xEF04)
    (6 . #xEF05)
    (7 . #xEF06)
    (8 . #xEF07)
    (9 . #xEF08)
    (ekm sans . ,ekm-scale-fall-back))
  )

  (time (#t
  ("+" . #xE08C)
  ("/+" . #xE08D)
  ("//" . #xE08E)
  ((4 . 4) . #xE08A)
  ((2 . 2) . #xE08B)
  ("C" . #xE08A)
  ("|C" . #xE08B)
  ("|2" . #xEC85)
  ("|3" . #xEC86)
  ("X" . #xE09C)
  ("~" . #xE09D)
  ))

  (colon (#t
    (#\: #xE043 #t #f)
  ))

  (segno (#t
    (#\S #xE04A #t 0.5)
    (#\= #xE04A #f 0.5)
  ))

  (barline (#t
    (-1 . #xE00B)
    (1  . #xE00C)
    (0  . #xE00D)
  ))

  (separator
  (default
    (0 . #xE007)
    (1 . #xE008)
    (+inf.0 . #xE009))
  )

  (dynamic (#t
  ("p" . #xE520)
  ("m" . #xE521)
  ("f" . #xE522)
  ("r" . #xE523)
  ("s" . #xE524)
  ("z" . #xE525)
  ("n" . #xE526)
  ("mp" . #xE52C)
  ("mf" . #xE52D)
  ("pf" . #xE52E)
  ("fp" . #xE534)
  ("pp" . #xE52B)
  ("ff" . #xE52F)
  ("ppp" . #xE52A)
  ("fff" . #xE530)
  ("pppp" . #xE529)
  ("ffff" . #xE531)
  ("ppppp" . #xE528)
  ("fffff" . #xE532)
  ("pppppp" . #xE527) ; not used
  ("ffffff" . #xE533) ; not used
  ("fz" . #xE535)
  ("sf" . #xE536)
  ("sfp" . #xE537)
  ("sfpp" . #xE538)
  ("sfz" . #xE539)
  ("sfzp" . #xE53A)
  ("sffz" . #xE53B)
  ("rf" . #xE53C)
  ("rfz" . #xE53D)
  ))

  (systemstart
  (brace
    (+inf.0 #xE000 . #xE001))
  (bracket
    (+inf.0 (#f ,(* -4 255/1000) #f #xE004 #xE003 0 #f)))
  )

  (mmrest
  (default #xE4F0 #xE4EF . #xE4F1)
  )

  (spanner
  (line
  )
  (trill
    (text . #xE566)
    (0 . #xEAA4)
    (1 #xEAA5 . #xEAA3)
    (2 #xEAA6 . #xEAA2)
    (3 #xEAA7 . #xEAA1)
    (4 #xEAA8 . #xEAA0))
  (vibrato
    (text . #xEACC)
    (0 . #xEADE)
    (1 #xEADF . #xEADD)
    (2 #xEAE0 . #xEADC)
    (3 #xEAE1 . #xEADB))
  (vibrato-small
    (text . #xEACC)
    (0 . #xEAD7)
    (1 #xEAD8 . #xEAD6)
    (2 #xEAD9 . #xEAD5)
    (3 #xEADA . #xEAD4))
  (vibrato-large
    (text . #xEACC)
    (0 . #xEAE5)
    (1 #xEAE6 . #xEAE4)
    (2 #xEAE7 . #xEAE3)
    (3 #xEAE8 . #xEAE2))
  (vibrato-smallest
    (text . #xEACC)
    (0 . #xEAD0)
    (1 #xEAD1 . #xEACF)
    (2 #xEAD2 . #xEACE)
    (3 #xEAD3 . #xEACD))
  (vibrato-largest
    (text . #xEACC)
    (0 . #xEAEC)
    (1 #xEAED . #xEAEB)
    (2 #xEAEE . #xEAEA)
    (3 #xEAEF . #xEAE9))
  (circular
    (text #xEAC4 . #xEACB)
    (0 . #xEAC9)
    (1 #xEAC8 . #xEACA)
    (2 #xEAC7 . #xEACA)
    (3 #xEAC6 . #xEACA)
    (4 #xEAC5 . #xEACA))
  (circular-constant
    (0 . #xEAC0)
    (1 #xEAC1 . #xEAC0)
    (2 #xEAC3 . #xEAC2))
  (wavy
    (0 . #xEAB5)
    (1 #xEAB6 . #xEAB4))
  (square
    (0 . #xEAB8)
    (1 #xEAB9 . #xEAB7))
  (sawtooth
    (0 . #xEABB)
    (1 #xEABC . #xEABA))
  (beam
    (text 0 . #xEB03)
    (0 . #xEAFB)
    (1 #xEAFA . #xEAFC)
    (2 #xEAF9 . #xEAFD)
    (3 #xEAF8 . #xEAFE)
    (4 #xEAF7 . #xEAFF)
    (5 #xEAF6 . #xEB00)
    (6 #xEAF5 . #xEB01)
    (7 #xEAF4 . #xEB02))
  )

  (fingering (#t #t
    ("th" . #xE624)
    ("ht" . #xE625)
    ("p" . #xED17)
    ("i" . #xED19)
    ("m" . #xED1A)
    ("a" . #xED1B)
    ("x" . #xED1D)
    ("T" . #xED16)
    ("t" . #xED18)
    ("c" . #xED1C)
    ("e" . #xED1E)
    ("o" . #xED1F)
    ("q" . #xED8E)
    ("s" . #xED8F)
    ("(" #xED28 . #xED8A)
    (")" #xED29 . #xED8B)
    ("[" #xED2A . #xED8C)
    ("]" #xED2B . #xED8D)
    ("." . #xED2C)
    ("," . #xED2D)
    ("/" . #xED2E)
    ("~~" . #xED20)
    ("~" . #xED21)
    ("-" . #xED22)
    ("M" . #xED23)
    ("RE" . #xE66F)
    ("R" . #xE66E)
    ("LE" . #xE671)
    ("L" . #xE670)
    ("S" . ,(markup #:ekm-scoop UP))
    ("P" . ,(markup #:ekm-scoop DOWN))
  ))

  (pedal (#t #t
  ("Ped." . #xE650)
  ("P" . #xE651)
  ("e" . #xE652)
  ("d" . #xE653)
  ("Sost." . #xE659)
  ("S" . #xE65A)
  ("." . #xE654)
  ("-" . #xE658)
  ("*" . #xE655)
  ("o" . #xE65D)
  ("," . #xE65B)
  ("'" . #xE65C)
  ("H" . #xE656)
  ("^" . #xE657)
  ("l" . #xE65E)
  ("m" . #xE65F)
  ("r" . #xE660)
  ("(" . #xE676)
  (")" . #xE677)
  ))

  (ottava (#t #t
  ("8va" . #xE512)
  ("8vb" . #xE51C)
  ("8ba" . #xE513)
  ("8^va" . #xE511)
  ("8" . #xE510)
  ("15ma" . #xE516)
  ("15mb" . #xE51D)
  ("15^ma" . #xE515)
  ("15" . #xE514)
  ("22ma" . #xE519)
  ("22mb" . #xE51E)
  ("22^ma" . #xE518)
  ("22" . #xE517)
  ("(" . #xE51A)
  (")" . #xE51B)
  ("bassa" . #xE51F)
  ("loco" . #xEC90)
  ("^a" . #xEC92)
  ("a" . #xEC91)
  ("^b" . #xEC94)
  ("b" . #xEC93)
  ("^m" . #xEC96)
  ("m" . #xEC95)
  ("^v" . #xEC98)
  ("v" . #xEC97)
  ))

  (ottavation
  (numbers
    (1 . "8")
    (2 . "15")
    (3 . "22"))
  (ordinals
    (1 "8va" . "8^va")
    (2 "15ma" . "15^ma")
    (3 "22ma" . "22^ma"))
  (simple-ordinals
    (1 "8vb" . "8va")
    (2 "15mb" . "15ma")
    (3 "22mb" . "22ma"))
  (ordinals-b
    (1 "8vb" . "8^va")
    (2 "15mb" . "15^ma")
    (3 "22mb" . "22^ma"))
  (ordinals-bassa
    (1 "8va__bassa" . "8^va")
    (2 "15ma__bassa" . "15^ma")
    (3 "22ma__bassa" . "22^ma"))
  (ordinals-ba
    (1 "8ba" . "8^va")
    (2 "15ba" . "15^ma")
    (3 "22ba" . "22^ma"))
  (numbers-ba
    (1 "8ba" . "8")
    (2 "15ba" . "15")
    (3 "22ba" . "22"))
  )

  (tuplet (#t
    (":" . #xE88A)
  ))

  (tremolo
  (beam-like
    (1 . #xE220)
    (2 . #xE221)
    (3 . #xE222)
    (4 . #xE223)
    (5 . #xE224))
  (fingered
    (1 . #xE225)
    (2 . #xE226)
    (3 . #xE227)
    (4 . #xE228)
    (5 . #xE229))
  (cue
    (1 . #f))
  )

  (stem (#t
  ;; tremolo marks
  ("buzzroll" . #xE22A)
  ("penderecki" . #xE22B)
  ("unmeasured" . #xE22C)
  ("unmeasuredS" . #xE22D)
  ("stockhausen" . #xE232)
  ;; stem decoration
  ("sprechgesang" . #xE645)
  ("halbGesungen" . #xE64B)
  ("sussurando" . #xE646)
  ("bowBehindBridge" . #xE618)
  ("bowOnBridge" . #xE619)
  ("bowOnTailpiece" . #xE61A)
  ("fouette" . #xE622)
  ("vibrato" . #xE623)
  ("damp" . #xE63B)
  ("stringNoise" . #xE694)
  ("multiphonics" . #xE607)
  ("deadNote" . #xE80D)
  ("crush" . #xE80C)
  ("rimShot" . #xE7FD)
  ("swish" . #xE808)
  ("turnRight" . #xE809)
  ("turnLeft" . #xE80A)
  ("turnRightLeft" . #xE80B)
  ("ricochet2" . #xE8D2)
  ("ricochet3" . #xE8D3)
  ("ricochet4" . #xE8D4)
  ("ricochet5" . #xE8D5)
  ("ricochet6" . #xE8D6)
  ))

  (grace
  (default
    (3 (#xE565 -0.596 . 2.168) . (#xE564 -0.644 . -2.456)))
  )

  (lv
  (default
    (+inf.0 #xE4BB . #xE4BA))
  )

  (arpeggio
  (default
    (0 (0 #xEAAA 0) . (0 #xEAA9 0))
    (1 (#xEAAE #xEAAA 0) . (0 #xEAA9 #xEAAD)))
  (swash
    (0 (0 #xEAAA #xEAAC) . (#xEAAB #xEAA9 0))
    (1 (#xEAAE #xEAAA #xEAAC) . (#xEAAB #xEAA9 #xEAAD)))
  )

  (cluster
  (default
    (-1 ((#xE12D #xE12E . #xE12C) 0 #xE0A0 #xE124 #xE128))
    (0 ((#xE130 #xE131 . #xE12F) 0 #xE0A2 #xE125 #xE129))
    (1 ((#xE133 #xE134 . #xE132) 0 #xE0A3 #xE126 #xE12A))
    (2 ((#xE136 #xE137 . #xE135) 0 #xE0A4 #xE127 #xE12B)))
  (harmonic
    (-1 ((#xE13D #xE13E . #xE13C) 0 #xE0DD #xE138 #xE13A))
    (0 ((#xE13D #xE13E . #xE13C) 0 #xE0DD #xE138 #xE13A))
    (1 ((#xE13D #xE13E . #xE13C) 0.5 #xE0DD #xE138 #xE13A))
    (2 ((#xE140 #xE141 . #xE13F) 0.4 #xE0DB #xE139 #xE13B)))
  (square
    (0 ((#xE146 #xE147 . #xE145) 0 #xE0B8))
    (1 ((#xE146 #xE147 . #xE145) -0.3 #xE0B8))
    (2 ((#xE143 #xE144 . #xE142) -0.3 #xE0B9)))
  )

  (note
  (ekm
    (0 . #f))
  (note
    (-1 . #xE1D0)
    (0 . #xE1D2)
    (1  #xE1D4 . #xE1D3)
    (2  #xE1D6 . #xE1D5)
    (3  #xE1D8 . #xE1D7)
    (4  #xE1DA . #xE1D9)
    (5  #xE1DC . #xE1DB)
    (6  #xE1DE . #xE1DD)
    (7  #xE1E0 . #xE1DF)
    (8  #xE1E2 . #xE1E1)
    (9  #xE1E4 . #xE1E3)
    (10 #xE1E6 . #xE1E5))
  (metronome
    (-1 . #xECA0)
    (0 . #xECA2)
    (1  #xECA4 . #xECA3)
    (2  #xECA6 . #xECA5)
    (3  #xECA8 . #xECA7)
    (4  #xECAA . #xECA9)
    (5  #xECAC . #xECAB)
    (6  #xECAE . #xECAD)
    (7  #xECB0 . #xECAF)
    (8  #xECB2 . #xECB1)
    (9  #xECB4 . #xECB3)
    (10 #xECB6 . #xECB5))
  )

  (percent (#t
  ("/" . #xE504)
  ("//" . #xE501)
  ("%" . #xE500)
  ("%%" . #xE501)
  ("%%%%" . #xE502) ; not used
  ))

  (toeheel (#t
  (toe #xE665 . -0.1)
  (vartoe #xE664 . 0.1)
  (varheel #xE662 . -0.1)
  (heel #xE661 . 0.1)
  (heelcircle #xE663 . 0)
  (tie (draw (0.85 . 0.85) 1.5 1.5 2.5))
  (((heel . ,UP) (toe . ,UP)) . #xE674)
  (((toe . ,UP) (heel . ,UP)) . #xE675)
  ))

  (harp (#t #t
  ("^"  . #xE680)
  ("-"  . #xE681)
  ("v"  . #xE682)
  ("|"  . #xE683)
  ("o^" . ,(markup #:ekm-harp-change #xE680 0.93))
  ("o-" . ,(markup #:ekm-harp-change #xE681 0))
  ("ov" . ,(markup #:ekm-harp-change #xE682 -0.93))
  (" "  . #f)
  ))

  (fret (#t
  ("." . #xE858)
  ("x" . #xE859)
  ("o" . #xE85A)
  (3 #xE850 . #xE851)
  (4 #xE852 . #xE853)
  (5 #xE854 . #xE855)
  (6 #xE856 . #xE857)
  ))

  (accordion
  (ekm
    (#f . 0))
  (dot . #xE8CA)
  (d
    ("1" . #xE8A4)
    ("10" . #xE8A1)
    ("11" . #xE8AB)
    ("1+0" . #xE8A2)
    ("1+1" #xE8C6 (76 . 50) (50 . 18))
    ("1-0" . #xE8A3)
    ("1-1" #xE8C6 (24 . 50) (50 . 18))
    ("20" . #xE8AE)
    ("21" . #xE8AF)
    ("2+0" . #xE8A6)
    ("2+1" . #xE8AC)
    ("2-0" #xE8C6 (24 . 50) (50 . 50))
    ("2-1" #xE8C6 (24 . 50) (50 . 50) (50 . 18))
    ("30" . #xE8A8)
    ("31" . #xE8B1)
    ("100" . #xE8A0)
    ("101" . #xE8A9)
    ("110" . #xE8A5)
    ("111" . #xE8AA)
    ("11+0" #xE8C6 (50 . 82) (76 . 50))
    ("11+1" #xE8C6 (50 . 82) (76 . 50) (50 . 18))
    ("11-0" #xE8C6 (50 . 82) (24 . 50))
    ("11-1" #xE8C6 (50 . 82) (24 . 50) (50 . 18))
    ("120" . #xE8B0)
    ("121" . #xE8AD)
    ("12+0" . #xE8A7)
    ("12+1" #xE8C6 (50 . 82) (50 . 50) (76 . 50) (50 . 18))
    ("12-0" #xE8C6 (50 . 82) (24 . 50) (50 . 50))
    ("12-1" #xE8C6 (50 . 82) (24 . 50) (50 . 50) (50 . 18))
    ("130" . #xE8B2)
    ("131" . #xE8B3))
  (sb
    ("Soprano" . #xE8B4)
    ("Alto" . #xE8B5)
    ("Tenor" . #xE8B6)
    ("Master" . #xE8B7)
    ("Soft Bass" . #xE8B8)
    ("Soft Tenor" . #xE8B9)
    ("Bass/Alto" . #xE8BA))
  (sb4
    ("Soprano" . #xE8B4)
    ("Alto" . #xE8B5)
    ("Tenor" #xE8C7 (50 . 87) (50 . 38))
    ("Master" #xE8C7 (50 . 87) (50 . 62) (50 . 38) (50 . 14))
    ("Soft Bass" #xE8C7 (50 . 62) (50 . 38) (50 . 14))
    ("Bass/Alto" . #xE8BA)
    ("Soft Bass/Alto" #xE8C7 (50 . 62) (50 . 14))
    ("Soft Tenor" . #xE8B9))
  (sb5
    ("Bass/Alto" . #xE8BA)
    ("Soft Bass/Alto" #xE8C7 (50 . 62) (50 . 14))
    ("Alto" #xE8C7 (38 . 85) (62 . 85) (50 . 62))
    ("Tenor" #xE8C7 (38 . 85) (62 . 85) (50 . 38))
    ("Master" #xE8C7 (38 . 85) (62 . 85) (50 . 62) (50 . 38) (50 . 14))
    ("Soft Bass" #xE8C7 (50 . 62) (50 . 38) (50 . 14))
    ("Soft Tenor" . #xE8B9)
    ("Soprano" . #xE8B4)
    ("Sopranos" #xE8C7 (38 . 85) (62 . 85))
    ("Solo Bass" #xE8C7 (50 . 14)))
  (sb6
    ("Soprano" . #xE8B4)
    ("Alto" #xE8C7 (50 . 62))
    ("Soft Tenor" . #xE8B9)
    ("Master" . #xE8B7)
    ("Alto/Soprano" #xE8C7 (50 . 87) (26 . 62))
    ("Bass/Alto" . #xE8BA)
    ("Soft Bass" . #xE8B8))
  (fb
    ("10" . #xE8BB)
    ("1" . #xE8BC)
    ("11" . #xE8BD)
    ("Master" . #xE8BE)
    ("Master 1" . #xE8BF)
    ("Master 11" . #xE8C0))
  (sq
    ("1" . #xE8C1)
    ("100" . #xE8C2)
    ("2" . #xE8C3)
    ("101" . #xE8C4)
    ("102" . #xE8C5))
  )

  (brass
  (bend
    (0 #xE5D9 . #xE5D6)
    (1 #xE5D8 . #xE5D5)
    (2 #xE5D7 . #xE5D4))
  (rough
    (0 (#xE5DF . #t) . #xE5D3)
    (1 (#xE5DE . #t) . #xE5D2)
    (2 (#xE5DD . #t) . #xE5D1))
  (smooth
    (0 (#xE5DC . #t) . #xE5EE)
    (1 (#xE5DB . #t) . #xE5ED)
    (2 (#xE5DA . #t) . #xE5EC))
  (scoop
    (0 #xE5E0 . #xE5D0))
  )

  (sign
  (serif
    "/" "/" #f "+")
  (time
    #f #xE08E #xEC84 #xE08D)
  )

  (fraction
  (ekm)
  (time
    (1/4 . #xE097)
    (1/2 . #xE098)
    (3/4 . #xE099)
    (1/3 . #xE09A)
    (2/3 . #xE09B))
  )

  (parens
  (default
    (ekm . ,make-ekm-lily-markup))
  (ekm
    (#x28 . #x29)
    (#x5B . #x5D)
    (#x7B . #x7D)
    (#x3C . #x3E))
  (dynamic
    (ekm . ,ekm-dynamic-parens))
  (hairpin
    (#xE542 . #xE543)
    (#xE544 . #xE545))
  (clef-modifier
    (fingering-italic . ,ekm:identity))
  (fingering
    (#xED28 . #xED29)
    (#xED2A . #xED2B))
  (fingering-italic
    (#xED8A . #xED8B)
    (#xED8C . #xED8D))
  (time
    (#xE092 . #xE093)
    (#xEC82 . #xEC83))
  ;(time-turned)
  ;(time-reversed)
  ;(tuplet)
  (chord
    (#xE875 . #xE876)
    (#xE877 . #xE878))
  (fbass
    (#xEA6A . #xEA6B)
    (#xEA68 . #xEA69))
  (func
    (#xEA91 . #xEA92)
    (#xEA8F . #xEA90)
    #f
    (#xEA93 . #xEA94))
  (notehead
    (#xE0F5 . #xE0F6))
  (accidental
    (#xE26A . #xE26B)
    (#xE26C . #xE26D))
  )

  (shared (#t #t
  (" " . ,(make-ekm-hspace-markup 1))
  ("____" . ,(make-ekm-hspace-markup 4))
  ("___" . ,(make-ekm-hspace-markup 2))
  ("__" . ,(make-ekm-hspace-markup 0.78))
  ("_" . ,(make-ekm-hspace-markup 0.17))
  ("'" . #f)
  ))

  (rhythm (#t #t
  ("8["
    (#xE1F0 #xE1F7)
  . (#xE1F1 #xE1F8))
  ("8.["
    (#xE1F0 #xE1F7 #xE1FC #xE1F7)
  . (#xE1F1 #xE1F8 #xE1FC #xE1F8))
  ("8..["
    (#xE1F0 #xE1F7 #xE1FC #xE1F7 #xE1FC #xE1F7)
  . (#xE1F1 #xE1F8 #xE1FC #xE1F8 #xE1FC #xE1F8))
  ("8-"
    (#xE1F2 #xE1F7)
  . (#xE1F3 #xE1F8))
  ("16["
    (#xE1F0 #xE1F9)
  . (#xE1F1 #xE1FA))
  ("16.["
    (#xE1F0 #xE1F9 #xE1FC #xE1F9)
  . (#xE1F1 #xE1FA #xE1FC #xE1FA))
  ("16-"
    (#xE1F4 #xE1F9)
  . (#xE1F5 #xE1FA))
  ("16+"
    (#xE1F2 #xE1F9)
  . (#xE1F3 #xE1FA))
  ("32["
    (#xE1F1 #xE1FB))
  ("32-"
    (#xE1F6 #xE1FB))
  ("32+"
    (#xE1F5 #xE1FB))
  ("(3"
    ,(make-ekm-concat-markup (list #xE1FE (make-ekm-hspace-markup 1) #xE1FF))
  . ,(make-ekm-concat-markup (list #xE201 (make-ekm-hspace-markup 1) #xE202)))
  ("n" #xE1F0 . #xE1F1)
  ("8]" #xE1F2 . #xE1F3)
  ("16]" #xE1F4 . #xE1F5)
  ("32]" . #xE1F6)
  ("8_" #xE1F7 . #xE1F8)
  ("16_" #xE1F9 . #xE1FA)
  ("32_" . #xE1FB)
  ("." . #xE1FC)
  ("~" . #xE1FD)
  ("16" #xECA9 . #xE1D9)
  ("1"  #xECA2 . #xE1D2)
  ("2"  #xECA3 . #xE1D3)
  ("4"  #xECA5 . #xE1D5)
  ("8"  #xECA7 . #xE1D7)
  ("32" #xECAB . #xE1DB)
  ("(" #xE1FE . #xE201)
  ("3" #xE1FF . #xE202)
  (")" #xE200 . #xE203)
  ("=" . ,(make-pad-x-markup 1 (make-ekm-text-markup #xE08F)))
  ("||" . ,(make-ekm-bar-line-markup #xE031))
  ("|." . ,(make-ekm-bar-line-markup #xE032))
  ("|" . ,(make-ekm-bar-line-markup #xE030))
  (";" . ,(make-ekm-bar-line-markup #xE037))
  ("!" . ,(make-ekm-bar-line-markup #xE036))
  ("'" . ,(make-ekm-bar-line-markup #xE039))
  ("," . ,(make-ekm-bar-line-markup #xE038))
  (" " . #f)
  ))

  (fbass (#t
  ("2\\+"  . #xEA53)
  ("4\\+"  . #xEA56)
  ("5\\\\" . #xEA59)
  ("5\\+"  . #xEA58)
  ("5/"    . #xEA5A)
  ("6\\\\" . #xEA5C)
  ("6\\+"  . #xEA6F)
  ("7\\+"  . #xEA5E)
  ("7\\\\" . #xEA5F)
  ("7/"    . #xECC0)
  ("9\\\\" . #xEA62)
  ("\\\\" . #xEA6E)
  ("\\+" . #xEA6C)
  ("/" . #xEA6D)
  ))

  (fbass-acc (#t
  (0 . #xEA65)
  (-1/2 . #xEA64)
  (1/2 . #xEA66)
  (-1 . #xEA63)
  (1 . #xEA67)
  (-3/2 . #xECC1)
  (3/2 . #xECC2)
  ))

  (lyric (#t
  (#\~ . #xE551)
  (#\n . #xE550)
  (#\w . #xE552)
  (#\_ . #xE553)
  (#\x25 . #xE555)
  (#\x . 0)
  ))

  (chord (#t
  (#\o . #xE870)
  (#\h . #xE871)
  (#\7 . #xE873)
  (#\+ . #xE872)
  (#\- . #xE874)
  ("\uE260" . #xED60)
  ("\uE261" . #xED61)
  ("\uE262" . #xED62)
  ("\uE263" . #xED63)
  ("\uE264" . #xED64)
  ("\uE265" . #xED65)
  ("\uE266" . #xED66)
  ))

  (analytics (#t #t
  ("H" . #xE860)
  ("CH" . #xE86A)
  ("RH" . #xE86B)
  ("N" . #xE861)
  ("[" . #xE862)
  ("]" . #xE863)
  ("Th" . #xE864)
  ("hT" . #xE865)
  ("ihT" . #xE866)
  ("iTh" . #xE867)
  ("T" . #xE868)
  ("iT" . #xE869)
  ))

  (func (#t #t
  ("<" . #xEA7A)
  (">" . #xEA7C)
  ("-" . ,(markup #:with-dimensions-from #:ekm-char #xEA70 #:ekm-char #xEA7B))
  ("DD" . #xEA81)
  ("/DD" . #xEA82)
  ("/D" . ,(make-ekm-combine-markup #xEA7F 0.4 0 #xE87B))
  ("Dp" . ,(make-ekm-combine-markup #xEA7F 2.1 -0.6 #xEA88))
  ("Sg" . ,(make-ekm-combine-markup #xEA89 2.1 -0.6 #xEA84))
  ("Sp" . ,(make-ekm-combine-markup #xEA89 2.1 -0.6 #xEA88))
  ("Tg" . ,(make-ekm-combine-markup #xEA8B 1.6 -0.6 #xEA84))
  ("Tp" . ,(make-ekm-combine-markup #xEA8B 1.6 -0.6 #xEA88))
  ("D" . #xEA7F)
  ("d" . #xEA80)
  ("SS" . #xEA7D)
  ("ss" . #xEA7E)
  ("S" . #xEA89)
  ("s" . #xEA8A)
  ("F" . #xEA99)
  ("G" . #xEA83)
  ("g" . #xEA84)
  ("I" . #xEA9A)
  ("i" . #xEA9B)
  ("K" . #xEA9C)
  ("k" . #xEA9D)
  ("L" . #xEA9E)
  ("l" . #xEA9F)
  ("M" . #xED00)
  ("m" . #xED01)
  ("N" . #xEA85)
  ;("^N" . #xED02)
  ("n" . #xEA86)
  ("P" . #xEA87)
  ("p" . #xEA88)
  ("r" . #xED03)
  ("T" . #xEA8B)
  ("t" . #xEA8C)
  ("V" . #xEA8D)
  ("v" . #xEA8E)
  ("(" . #xEA91)
  (")" . #xEA92)
  ("[" . #xEA8F)
  ("]" . #xEA90)
  ("{" . #xEA93)
  ("}" . #xEA94)
  ("..+" . #xEA96)
  (".." . #xEA95)
  ("+" . #xEA98)
  ("o" . #xEA97)
  ("bb" . #xED64)
  ("b" . #xED60)
  ("#" . #xED62)
  ("x" . #xED63)
  ("=" . #xED61)
  ("?" . ,(markup #:with-dimensions-from #:ekm-char #xEA70 ""))
  )
  (pivot .
    ((draw . (-0.15 . 0.15))
     ,(markup #:ekm-func-pivot START) .
     ,(markup #:ekm-func-pivot STOP)))
  )

  (arrow
  (black . #xEB60)
  (ekm
    (0 0 1 2 3 4 5 6 7)
    (1 0)
    (2 0 4)
    (4 0 2 4 6)
    (-1 . #(0 (0 . -45) (0 . -90) (1 . ,Y) (0 . ,Y) (7 . ,Y) (2 . ,X) (1 . ,X)
            0 (8 . -45) (8 . -90) (9 . ,Y))))
  (white . #xEB68)
  (open . #xEB70)
  (black-head . #xEB78)
  (white-head . #xEB80)
  (open-head . #xEB88)
  )

  (beater
  (xyl-soft . #xE770)
  (ekm
    (0 0 4 1 7)
    (1 0)
    (2 0 4)
    (4 0 4 1 7)
    (-1 . #(0 (0 . -30) (0 . -90) (1 . ,Y) (0 . ,Y) (7 . ,Y) (2 . ,X) (1 . ,X)
            0 (8 . -30) (8 . -90) (9 . ,Y))))
  (xyl-medium . #xE774)
  (xyl-hard . #xE778)
  (xyl-wood . #xE77C)
  (glsp-soft . #xE780)
  (glsp-hard . #xE784)
  (timpani-soft . #xE788)
  (timpani-medium . #xE78C)
  (timpani-hard . #xE790)
  (timpani-wood . #xE794)
  (yarn-soft . #xE7A2)
  (yarn-medium . #xE7A6)
  (yarn-hard . #xE7AA)
  (gum-soft . #xE7BB)
  (gum-medium . #xE7BF)
  (gum-hard . #xE7C3)
  (bass-soft . #(#xE798 #xE799))
  (bass-medium . #(#xE79A #xE79B))
  (bass-hard . #(#xE79C #xE79D))
  (bass-metal . #(#xE79E #xE79F))
  (bass-double . #(#xE7A0 #xE7A1))
  (stick . #(#xE7E8))
  (stick-snare . #(#xE7D1 #xE7D2))
  (stick-jazz . #(#xE7D3 #xE7D4))
  (hammer-wood . #(#xE7CB #xE7CC))
  (hammer-plastic . #(#xE7CD #xE7CE))
  (hammer-metal . #(#xE7CF #xE7D0))
  (superball . #xE7AE)
  (wound-hard . #xE7B3)
  (wound-soft . #xE7B7)
  (metal . #xE7C7)
  (brass-mallets . #(#xE7D9 #xE7DA #xE7ED #xE7EE))
  (triangle . #(#xE7D5 #xE7D6))
  (triangle-plain . #(#xE7EF))
  (wire-brushes . #(#xE7D7 #xE7D8))
  (mallet . #(#xE7DF #xE7EC))
  (metal-hammer . #(#xE7E0))
  (hammer . #(#xE7E1))
  (hand . #(#xE7E3))
  (finger . #(#xE7E4))
  (fist . #(#xE7E5))
  (fingernails . #(#xE7E6))
  )

  (level
  (fader
    (-1 #xEB2C . #xEB2D)
    (0 . #xEB2E)
    (20 . #xEB2F)
    (40 . #xEB30)
    (60 . #xEB31)
    (80 . #xEB32)
    (100 . #xEB33)
    (+inf.0 . #f))
  (midi
    (-1 . 20)
    (0 . #xEB36)
    (20 . #xEB37)
    (40 . #xEB38)
    (60 . #xEB39)
    (80 . #xEB3A)
    (100 . #xEB3B)
    (+inf.0 . #f))
  )

  (misc (#t
    (eyeglasses . #xEC62)
    (metronome . ,(markup #:filled-box '(0 . 0.3) '(-0.7 . 0.7) 0.15))
  ))
))

#(define (ekm:merge-type type tab)
  (let ((ttab (assq-ref ekm:types type)))
    (if ttab
      (for-each (lambda (s)
        (let ((stab (assq-ref ttab (car s))))
          (if stab
            (if (eq? #t (car s))
              (if (eq? #t (car stab))
                ;; merge tokens
                (for-each (lambda (e)
                  (let fnd ((t stab))
                    (if (null? (cdr t))
                      (set-cdr! t (cons* e '())) ; add
                    (if (string-prefix? (caadr t) (car e))
                      (if (= (string-length (caadr t)) (string-length (car e)))
                        (set-cdr! (cadr t) (cdr e)) ; replace
                        (set-cdr! t (cons* e (cdr t)))) ; insert before same prefix
                      (fnd (cdr t))))))
                  (cdr s))
                ;; merge ids
                (for-each (lambda (e)
                  (let ((ee (assoc (car e) stab)))
                    (if ee
                      (set-cdr! ee (cdr e)) ; replace
                      (append! stab (list e))))) ; add
                  (cdr s)))
              (assq-set! ttab (car s) (cdr s))) ; replace table
            (append! ttab (list s))))) ; add table
        tab))))

ekmMergeType =
#(define-void-function (type tab)
  (symbol? cheap-list?)
  (case type
    ((defaults)
      (for-each (lambda (e)
        (set! ekmd:defaults (assv-set! ekmd:defaults (car e) (cdr e))))
        tab))
    ((glyphs)
      (for-each (lambda (e)
        (set! ekmd:glyphs (assv-set! ekmd:glyphs (car e) (cdr e))))
        tab))
    (else
      (ekm:merge-type type tab)
      (if (eq? 'clef type) (ekm-init-clef (cdar tab))))))


%% SMuFL switches

ekmSmuflOn =
#(define-music-function (type)
  (symbol-list-or-symbol?)
  (let* ((typ (if (symbol? type) (list type) type))
         (neg (if (and (not (null? typ)) (eq? '- (car typ))) not identity))
         (typ (if (neg #f) (cdr typ) typ))
         (all (memq 'all typ))
         (music #{ #}))
    (define (on t m)
      (if (neg (or all (memq t typ)))
        (if (procedure? m)
          (m t)
          (set! music #{ #music #m #}))))

    (on 'staff #{
      \override Staff.StaffSymbol.thickness =
        #(* 10 (ekm:md 'staffLineThickness))
      \override Staff.StaffSymbol.ledger-line-thickness =
        #(cons (/ (ekm:md 'legerLineThickness) (ekm:md 'staffLineThickness)) 0.1)
      \override BarLine.hair-thickness = #(* 10 (ekm:md 'thinBarlineThickness))
      \override BarLine.thick-thickness = #(* 10 (ekm:md 'thickBarlineThickness))
      \override BarLine.kern = #(* 10 (ekm:md 'barlineSeparation))
      \override BarLine.segno-kern = #(* 10 (ekm:md 'barlineSeparation))
    #})
    (on 'clef #{
      \override Clef.stencil = #ekm-clef
      \override CueClef.stencil = #ekm-clef
      \override CueEndClef.stencil = #ekm-clef
      \override ClefModifier.stencil = #ekm-clef-modifier
      \override ClefModifier.parent-alignment-X = #ekm-clef-modifier-alignment
      \set clefTranspositionFormatter = #ekm-clef-mod
      \set cueClefTranspositionFormatter = #ekm-clef-mod
    #})
    (on 'clef (lambda (t) (set! ekm:clef-on #t)))
    (on 'time #{
      \override Timing.TimeSignature.stencil =
        #(if (ly:version? < '(2 26)) ekm-timesig ekm-time-signature)
    #})
    (on 'metronome #{
      \set metronomeMarkFormatter = #ekm-format-metronome
      \override MetronomeMark.style = #'metronome
    #})
    (on 'notehead #{
      \ekmOn #'NoteHead #(ekm-notehead #f)
      \override NoteHead.stem-attachment = #ekm-stem-attachment
      \override AmbitusNoteHead.stencil = #(ekm-notehead 0)
    #})
    (on 'dot #{
      \override Dots.stencil = #ekm-dots
    #})
    (on 'flag #{
      \override Flag.stencil = #ekm-flag
      \override Flag.style = #'default
      \override Stem.stencil = #ekm-stem-print
      \override Stem.thickness = #(/ (ekm:md 'stemThickness) (ekm:md 'staffLineThickness))
    #})
    (on 'rest #{
      \override Rest.stencil = #ekm-rest
      \override MultiMeasureRest.stencil = #ekm-mmr
      \override MultiMeasureRestNumber.stencil = #ekm-mmr-number
    #})
    (on 'systemstart #{
      \override SystemStartBrace.stencil = #ekm-system-start
      \override SystemStartBracket.stencil = #ekm-system-start
      \override SystemStartBracket.thickness = #(ekm:md 'bracketThickness)
    #})
    (on 'dynamic #{
      \override DynamicText.stencil = #ekm-dyntext
    #})
    (on 'script #{
      \ekmOn #'Script #ekm-script
    #})
    (on 'lv #{
      \override LaissezVibrerTie.stencil = #ekm-lvtie
    #})
    (on 'textspan #{
      \override TextSpanner.after-line-breaking = #ekm-spanner
    #})
    (on 'trill #{
      \override TrillSpanner.after-line-breaking = #ekm-spanner
      \override TrillPitchHead.stencil = #ekm-trillpitch-head
      \override TrillPitchParentheses.stencils = #ekm-calc-parenthesis-stencils
    #})
    (on 'segno ekm-bar-init)
    (on 'colon ekm-bar-init)
    (on 'percent #{
      \override RepeatSlash.stencil = #ekm-repeat
      \override DoubleRepeatSlash.stencil = #ekm-doublerepeat
      \override PercentRepeat.stencil = #ekm-percent
      \override DoublePercentRepeat.stencil = #ekm-doublepercent
    #})
    (on 'tremolo #{
      \override StemTremolo.stencil = #(ekm-repeat-tremolo #f)
    #})
    (on 'arpeggio #{
      \ekmOn #'Arpeggio #ekm-arpeggio
    #})
    (on 'tuplet #{
      \override TupletNumber.text = #ekm-tuplet-number::calc-denominator-text
    #})
    (on 'fingering #{
      \ekmOn #'Fingering #(ekm-fingering 5)
      \ekmOn #'StrokeFinger #(ekm-fingering 0)
    #})
    (on 'stringnumber #{
      \ekmOn #'StringNumber #ekm-stringnumber
    #})
    (on 'fbass #{
      \set figuredBassFormatter = #ekm-fbass
    #})
    (on 'pedal #{
      \override SustainPedal.stencil = #ekm-pedal
      \override SostenutoPedal.stencil = #ekm-pedal
      \override UnaCordaPedal.stencil = #ekm-pedal
    #})
    (on 'lyric #{
      \override LyricText.stencil = #ekm-lyric-text
    #})
    (on 'chord #{
      \override ChordName.stencil = #(lambda (grob)
        (ekm:chord-set! (ly:grob-property grob 'text) #f)
        (if (defined? 'ekm:chord-acc-set!)
          (ekm:chord-acc-set! (ly:grob-property grob 'text) #f))
        (ly:text-interface::print grob))
    #})
    music))

ekmSmuflOff =
#(define-music-function (type)
  (symbol-list-or-symbol?)
  (let* ((typ (if (symbol? type) (list type) type))
         (neg (if (and (not (null? typ)) (eq? '- (car typ))) not identity))
         (typ (if (neg #f) (cdr typ) typ))
         (all (memq 'all typ))
         (music #{ #}))
    (define (on t m)
      (if (neg (or all (memq t typ)))
        (if (procedure? m)
          (m t)
          (set! music #{ #music #m #}))))

    (on 'staff #{
      \revert Staff.StaffSymbol.thickness
      \revert Staff.StaffSymbol.ledger-line-thickness
      \revert BarLine.hair-thickness
      \revert BarLine.thick-thickness
      \revert BarLine.kern
      \revert BarLine.segno-kern
    #})
    (on 'clef #{
      \revert Clef.stencil
      \revert CueClef.stencil
      \revert CueEndClef.stencil
      \revert ClefModifier.stencil
      \revert ClefModifier.parent-alignment-X
      \unset clefTranspositionFormatter
      \unset cueClefTranspositionFormatter
    #})
    (on 'clef (lambda (t) (set! ekm:clef-on #f)))
    (on 'time #{
      \revert Timing.TimeSignature.stencil
    #})
    (on 'metronome #{
      \unset metronomeMarkFormatter
      \revert MetronomeMark.style
    #})
    (on 'notehead #{
      \ekmOff #'NoteHead
      \revert NoteHead.stem-attachment
      \revert AmbitusNoteHead.stencil
    #})
    (on 'dot #{
      \revert Dots.stencil
    #})
    (on 'flag #{
      \revert Flag.stencil
      \revert Flag.style
      \revert Stem.stencil
      \revert Stem.thickness
    #})
    (on 'rest #{
      \revert Rest.stencil
      \revert MultiMeasureRest.stencil
      \revert MultiMeasureRestNumber.stencil
    #})
    (on 'systemstart #{
      \revert SystemStartBrace.stencil
      \revert SystemStartBracket.stencil
      \revert SystemStartBracket.thickness
    #})
    (on 'dynamic #{
      \revert DynamicText.stencil
    #})
    (on 'script #{
      \ekmOff #'Script
    #})
    (on 'lv #{
      \revert LaissezVibrerTie.stencil
    #})
    (on 'textspan #{
      \revert TextSpanner.after-line-breaking
    #})
    (on 'trill #{
      \revert TrillSpanner.after-line-breaking
      \revert TrillPitchHead.stencil
      \revert TrillPitchParentheses.stencils
    #})
    (on 'percent #{
      \revert RepeatSlash.stencil
      \revert DoubleRepeatSlash.stencil
      \revert PercentRepeat.stencil
      \revert DoublePercentRepeat.stencil
    #})
    (on 'tremolo #{
      \revert StemTremolo.stencil
    #})
    (on 'arpeggio #{
      \ekmOff #'Arpeggio
    #})
    (on 'tuplet #{
      \revert TupletNumber.text
    #})
    (on 'fingering #{
      \ekmOff #'Fingering
      \ekmOff #'StrokeFinger
    #})
    (on 'stringnumber #{
      \ekmOff #'StringNumber
    #})
    (on 'fbass #{
      \unset figuredBassFormatter
    #})
    (on 'pedal #{
      \revert SustainPedal.stencil
      \revert SostenutoPedal.stencil
      \revert UnaCordaPedal.stencil
    #})
    (on 'lyric #{
      \revert LyricText.stencil
    #})
    (on 'chord #{
      \revert ChordName.stencil
    #})
    music))


%% Initializations

#(let* ((font (ly:get-option 'ekmfont))
        (font (if font (symbol->string font)
              (if (defined? 'ekmFont) ekmFont "")))
        (paths (string-suffix? "#" font))
        (font (if paths (string-drop-right font 1) font))
        (font (if (string-null? font) "Ekmelos" font))
        (fname (string-downcase font))
        (pname (string-append fname "-paths.ily"))
        (dir (ly:get-option 'ekmmetadata))
        (dir (if dir (symbol->string dir)
             (if (defined? 'ekmMetadata) ekmMetadata "")))
        (cr (string-suffix? "#" dir))
        (dir (if cr (string-drop-right dir 1) dir))
        (mdname (string-append "ekmd-" fname ".scm"))
        (tab (ekmd:load dir font mdname)))

  ;; create metadata table
  (if (or cr (not tab))
    (let* ((tpl (ekmd:set-dg! (ekmd:load dir font "ekmd-template.scm")))
           (types (or (ekmd:load dir font (string-append "types-" fname ".scm"))
                      (ekmd:load dir font "types-template.scm")
                      '()))
           (md (ekmd:read
                dir font font
                '((fontName . #t)
                  (fontVersion . #t)
                  (engravingDefaults (#t . #\d))
                  (glyphsWithAnchors
                    ("flag" (stemDownSW . #\01) (stemUpNW . #\02))
                    ("note" (stemDownNW . #\02) (stemUpSE . #\03)))
                  (optionalGlyphs
                    (#t (codepoint . #\c))))
                '(("flag" (#f . #f) (#f . #f))))))
      (if (and tpl md)
        (begin
          (ekmd:name->cp (append ekmd:glyphnames (or (assq-ref md 'optionalGlyphs) '())))
          (set! tab (list 'quasiquote (list
            (cons 'fontName font)
            (cons 'fontVersion (assq-ref md 'fontVersion))
            (cons 'defaults ekmd:defaults)
            (cons 'glyphs ekmd:glyphs)
            (cons 'types types))))
          (ekmd:save (string-append ekmd:dir "/" mdname) tab)))))

  (set! ekm:font-name font)
  (set! ekm:draw-paths paths)

  (set! tab (primitive-eval tab))
  (ekmd:set-dg! tab)
  (for-each (lambda (t)
    (ekm:merge-type (car t) (cdr t)))
    (or (assq-ref tab 'types) '()))

  (if (and paths (not (defined? 'ekm-path-stencil)) (ly:find-file pname))
    (ly:parser-include-string (format #f "\\include \"~a\"\n" pname))))

#(set! ekm:draw-paths (and ekm:draw-paths (defined? 'ekm-path-stencil)))

%% Symbols for frequently used types
#(define ekm-notehead-tab (assq-ref ekm:types 'notehead))
#(define ekm-flag-tab (assq-ref ekm:types 'flag))
#(define ekm-rest-tab (assq-ref ekm:types 'rest))
#(define ekm-shared-tab (ekm:assid 'shared #f))

#(ekm-init-stemlength)
#(ekm-init-clef #f)
