(in-package :om)

;==================================================

;==================================================
; SAVE-PICTURE-SAFE: zapis PICTURE (tlo + grafiki) bez wyciekow pamieci.
; save-picture z OM przy with-graphics = t za kazdym razem tworzy bufor
; graficzny (pixmap), metaplik i obraz i zadnego z nich nie zwalnia.
; Przy zapisie wielu klatek 1920x1080 w petli (mapcar/mapc) po kilkudziesieciu
; klatkach system przerywa OM (Abort(6) w __pthread_kill). Ta wersja robi
; to samo, ale zwalnia wszystko po kazdym zapisie.

(defun picture-file-type (file)   ; ukryj
  "File format by the file extension (TIFF by default)."
  (let ((ext (string-downcase (or (pathname-type (pathname file)) ""))))
    (cond ((string= ext "png") :png)
          ((member ext '("jpg" "jpeg") :test #'string=) :jpeg)
          ((string= ext "bmp") :bmp)
          (t :tiff))))

(defun picture-render-image (self view bg w h pictsize mode with-graphics)   ; ukryj
  "Draws a PICTURE into a new w x h image. MODE: :bg (background from the image BG or white),
:black, :white (uniform background - to compute the transparency of the graphics).
Returns the image; the caller frees it (gp:free-image)."
  (let ((metafile nil))
    (unwind-protect
        (progn
          (setf metafile
                (capi:with-internal-metafile (port :pane nil :bounds (list 0 0 w h))
                  (let ((oa::*curstream* port) (oa::*pox* 0) (oa::*poy* 0))
                    (cond ((and (eq mode :bg) bg)
                           (gp:draw-image port bg 0 0
                                          :from-width (gp:image-width bg) :from-height (gp:image-height bg)
                                          :to-width w :to-height h))
                          (t (om-with-fg-color nil (if (eq mode :black) *om-black-color* *om-white-color*)
                               (om-fill-rect 0 0 w h))))
                    (when with-graphics
                      (loop for o in (extraobjs self)
                            do (draw-pict-extraobj nil o (om-make-point 0 0) pictsize))))))
          (capi:draw-metafile-to-image view metafile))
      (when metafile (ignore-errors (capi:free-metafile metafile))))))

(defun picture-image-bgra (view image)   ; ukryj
  "Pixels of the image as a byte vector B G R A (row by row), width, height."
  (let* ((ia (gp:make-image-access view image))
         (w (gp:image-access-width ia))
         (h (gp:image-access-height ia))
         (v (make-array (* w h 4) :element-type '(unsigned-byte 8))))
    (unwind-protect
        (progn (gp:image-access-transfer-from-image ia)
               (gp:image-access-pixels-to-bgra ia v))
      (gp:free-image-access ia))
    (values v w h)))

(defun picture-bg-pixel-rows (self w h)   ; ukryj
  "Background of a PICTURE as a list of rows (r g b) 0..1, if the background was given as a list of pixels of size w x h; otherwise nil."
  (let ((bg (slot-value self 'background)))
    (when (and (consp bg) (consp (car bg))
               (= (length bg) h) (= (length (car bg)) w))
      (mapcar #'(lambda (row)
                  (mapcar #'(lambda (px)
                              (if (consp px)
                                  (list (float (first px) 1d0) (float (second px) 1d0) (float (third px) 1d0))
                                  (let ((v (float px 1d0))) (list v v v))))
                          row))
              bg))))

(defun picture-hdr-rows (base-rows black white w h)   ; ukryj
  "Composes the background (BASE-ROWS, 0..1, full precision) with graphics drawn on black (BLACK)
and white (WHITE) backgrounds (BGRA vectors). Transparency of the graphics in channel c: a = 1 - (W - B)/255,
result = background*(1 - a) + B/255. Without graphics (BLACK nil) returns the background."
  (if (null black)
      base-rows
      (loop for row in base-rows
            for j from 0
            collect (loop for px in row
                          for i from 0
                          collect (let ((k (* 4 (+ (* j w) i))))
                                    (loop for c from 0 below 3
                                          for bi = (- (+ k 2) c)   ; BGRA: R = k+2, G = k+1, B = k
                                          collect (let* ((b (/ (aref black bi) 255d0))
                                                         (wv (/ (aref white bi) 255d0))
                                                         (a (max 0d0 (min 1d0 (- 1d0 (- wv b))))))
                                                    (max 0d0 (min 1d0 (+ (* (nth c px) (- 1d0 a)) b))))))))))

(defun picture-bgra-rows (v w h)   ; ukryj
  "BGRA vector -> list of rows (r g b) 0..1."
  (loop for j below h
        collect (loop for i below w
                      collect (let ((k (* 4 (+ (* j w) i))))
                                (list (/ (aref v (+ k 2)) 255d0)
                                      (/ (aref v (+ k 1)) 255d0)
                                      (/ (aref v k) 255d0))))))

(defmethod! save-picture-safe ((self picture) &optional (path nil) (with-graphics t) (size nil) (hdr nil))
  :icon 9112
  :initvals '(nil nil t nil nil)
  :indoc '("a PICTURE object" "file path" "t = with graphics (3rd input of PICTURE), nil = background only"
           "size (om-make-point w h) or nil" "nil = plain save; t / :hlg = 16-bit PNG Rec.2020 HLG; :sdr = 16-bit PNG without HDR")
  :doc "Saves a PICTURE to a file - like save-picture, but without memory leaks,
so it is suitable for saving many frames in a loop.
<path> path; nil = file dialog.
<with-graphics> t = background together with vector graphics (default), nil = background only.
<size> image size (om-make-point width height); nil = size of the background.
<hdr> nil = format by extension (.png, .jpg, .bmp, otherwise TIFF), 8 bit;
      t or :hlg = 16-bit PNG tagged Rec.2020 HLG (like save-hdr-png);
      :sdr = 16-bit PNG without an HDR tag.
   With HDR a background given as a list of pixels keeps full precision (16 bit), and the graphics
   are drawn over it with anti-aliased edges. A background from a file and a size other than the
   background give 8-bit background precision. Graphic colours are HLG signal values, like the background pixels.
Returns the path of the saved file."
  (let ((file (or path (om-choose-new-file-dialog :directory (def-save-directory)
                                                   :types '("PNG File" "*.png" "TIFF File" "*.tiff;*.tif"
                                                            "JPEG File" "*.jpg;*.jpeg" "BMP File" "*.bmp")))))
    (when file
      (let* ((view oa::*record-view*)
             (pict (thepict self))
             (bg (when pict (gp:load-image view pict)))
             (pictsize (or size
                           (and bg (om-make-point (gp:image-width bg) (gp:image-height bg)))
                           (om-make-point 100 100)))
             (w (om-point-h pictsize))
             (h (om-point-v pictsize))
             (images nil))
        (unwind-protect
            (if (null hdr)
                ;; zwykly zapis 8 bit
                (let ((image (picture-render-image self view bg w h pictsize :bg with-graphics)))
                  (push image images)
                  (gp:externalize-and-write-image view image file
                                                  :type (picture-file-type file) :if-exists :supersede))
                ;; PNG 16 bit (HLG albo SDR)
                (let* ((graphics (and with-graphics (extraobjs self)))
                       (base (or (picture-bg-pixel-rows self w h)
                                 (let ((img (picture-render-image self view bg w h pictsize :bg nil)))
                                   (push img images)
                                   (picture-bgra-rows (picture-image-bgra view img) w h))))
                       (black nil) (white nil))
                  (when graphics
                    (let ((ib (picture-render-image self view nil w h pictsize :black t))
                          (iw (picture-render-image self view nil w h pictsize :white t)))
                      (push ib images) (push iw images)
                      (multiple-value-bind (v vw vh) (picture-image-bgra view ib)
                        (unless (and (= vw w) (= vh h))
                          (error "save-picture-safe: the picture is ~Ax~A instead of ~Ax~A" vw vh w h))
                        (setf black v))
                      (setf white (picture-image-bgra view iw))))
                  (save-hdr-png (picture-hdr-rows base black white w h) (namestring file)
                                :transfer (if (eq hdr :sdr) :sdr :hlg))))
          ;; sprzatanie - zawsze, takze po bledzie
          (dolist (im images) (ignore-errors (gp:free-image view im)))
          (when bg (ignore-errors (gp:free-image view bg))))
        file))))

(defun save-picture-safe-test (&optional (n 200))   ; ukryj
  "Saves a 64x48 image (background from a list of pixels) N times to a temporary file and checks that the file was created."
  (let* ((pix (loop for y below 48 collect
                    (loop for x below 64 collect (list (/ x 64.0) (/ y 48.0) 0.5 1))))
         (pic (let ((p (make-instance 'picture))) (setf (background p) pix) p))
         (file "/tmp/save-picture-safe-test.png")
         (ok (ignore-errors
               (dotimes (i n) (save-picture-safe pic file t))
               (probe-file file))))
    (let* ((hdr-file "/tmp/save-picture-safe-test-hdr.png")
           (hdr-ok (ignore-errors (save-picture-safe pic hdr-file t nil t) (probe-file hdr-file)))
           ;; skladanie: czarna grafika o kryciu ok. 50% (W = 128, B = 0) na tle 0.8 -> 0.8 * 128/255
           (mix-ok (let ((r (picture-hdr-rows '(((0.8d0 0.8d0 0.8d0)))
                                              (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(0 0 0 255))
                                              (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(128 128 128 255))
                                              1 1)))
                     (< (abs (- (first (caar r)) (+ (* 0.8d0 (/ 128 255d0)) 0d0))) 1d-9))))
      (om-print (format nil "save-picture-safe-test (~A saves): ~A, HDR: ~A, compositing: ~A"
                        n (if ok "OK" "ERROR") (if hdr-ok "OK" "ERROR") (if mix-ok "OK" "ERROR")))
      (and ok hdr-ok mix-ok t))))

;==================================================
; CYFRY I KRZYWE BPC JAKO GRAFIKI PICTURE
; numb-to-pic, digits-to-pic i bpc-lib-to-pic-color - dawne podlatki z ~/OMWork/om8/elements
; (numb-to-pic, t1, bpc-lib-to-pic-color) uzywane w latce "display 7".
; Ksztalty cyfr: numbers-xs-ys / *numbers-xs-ys* (utils.lisp, wczytywany po tym pliku).

(defun pic-digit-shapes (numb-xs-ys)   ; ukryj
  "NUMB-XS-YS or, when nil, *numbers-xs-ys* (defined in utils.lisp, which is loaded after this file)."
  (or numb-xs-ys (symbol-value '*numbers-xs-ys*)))

(defun pic-graphic-color (color)   ; ukryj
  "OM colour for a graphic-object from an OM colour, a hex string or a list (r g b):
0..255 like make-color-255, or 0..1 when no value is above 1. nil = black."
  (cond ((null color) (om-make-color 0 0 0))
        ((om-color-p color) color)
        ((stringp color) (pic-graphic-color (hex->rgb color)))
        ((and (consp color) (every #'realp color))
         (if (every #'(lambda (v) (<= v 1)) color)
             (om-make-color (first color) (second color) (third color))
             (make-color-255 (first color) (second color) (third color))))
        (t color)))

(defun digit-pic-points (shape scale x0 width)   ; ukryj
  "Points (x y) 0..1 of a digit shape (xs ys) from numbers-xs-ys in a cell of the unit square:
x = x0 + width * (1/2 + scale * xs), y = 1 - (1/2 + scale * ys)."
  (let ((s (om+ (om* shape scale) 1/2)))
    (mat-trans (list (om+ x0 (om* width (first s))) (om- 1 (second s))))))

(defun number-digit-places (num ndigits)   ; ukryj
  "Digits of NUM in NDIGITS places, from the highest: a list of (leading-zero digit).
leading-zero is t for the zeros before the first other digit (never for the last place).
Digits above NDIGITS places are dropped."
  (let ((temp (list t nil num)))
    (cdr (loop for i from ndigits downto 0
               do (setf temp (cons (first temp) (multiple-value-list (floor (third temp) (expt 10 i))))
                        (first temp) (and (first temp) (if (= i 0) nil (= (second temp) 0))))
               collect (butlast temp)))))

(defmethod! numb-to-pic ((n t) (numb-xs-ys t) (color t) (weight t) &key (scale 3/8))
  :icon 9112
  :numouts 2
  :initvals '(0 nil (0 0 0) 1)
  :indoc '("digit 0-9" "digit shapes, e.g. (numbers-xs-ys 1 25); nil = *numbers-xs-ys*"
           "colour: OM colour, (r g b) or hex string" "line width")
  :outdoc '("PICTURE with the digit" "graphic-object")
  :doc "Draws the digit <n> (0-9) as a graphic-object (free shape) in the unit square of a PICTURE.
<numb-xs-ys> digit shapes, e.g. (numbers-xs-ys 1 25); nil = *numbers-xs-ys* (the same shapes).
<color> OM colour, (r g b) 0..255 like make-color-255 (0..1 when no value is above 1)
or a hex string, e.g. \"#7fffff\".
<weight> line width.
<scale> digit size: 3/8 (default) = 3/4 of the picture height.
Output 1: a PICTURE with the digit; output 2: the graphic-object, to combine with other graphics
in the 3rd input (graphics) of PICTURE."
  (let ((shapes (pic-digit-shapes numb-xs-ys)))
    (if (not (and (integerp n) (< -1 n (length shapes))))
        (progn
          (om-print (format nil "numb-to-pic: ~A is not a digit 0-~A" n (1- (length shapes))))
          (values nil nil))
        (let ((g (make-instance 'graphic-object
                                :graph-type 'pen
                                :graph-points (digit-pic-points (nth n shapes) scale 0 1)
                                :graph-color (pic-graphic-color color)
                                :graph-line t :graph-size weight :graph-fill t))
              (p (make-instance 'picture)))
          (setf (graphics p) (list g))
          (values p g)))))

(defmethod! digits-to-pic ((num t) (ndigits integer) (weight t) (scale t)
                           &key (color '(255 255 0)) (bg-color '(16 16 32)) (numb-xs-ys nil))
  :icon 9112
  :initvals '(0 4 1 3/8)
  :indoc '("number (integer >= 0)" "number of digit places" "line width" "digit size (3/8 = 3/4 of the height)")
  :doc "Draws the number <num> as a row of <ndigits> digits, like a counter, for the 3rd input (graphics)
of PICTURE: a background rectangle and one graphic-object (free shape) per digit, each digit in its own cell.
Leading zeros are not drawn; a number with more digits than <ndigits> shows only its last <ndigits> digits.
For anything other than an integer >= 0 only the background is returned.
<weight> line width; <scale> digit size: 3/8 = 3/4 of the picture height.
<color> digits (default yellow), <bg-color> background (default dark blue, nil = none):
OM colour, (r g b) 0..255 (0..1 when no value is above 1) or a hex string.
<numb-xs-ys> digit shapes, nil = *numbers-xs-ys* (see numb-to-pic)."
  (let ((bg (when bg-color
              (make-instance 'graphic-object
                             :graph-type 'rect :graph-points (list (list 0 0) (list 1 1))
                             :graph-color (pic-graphic-color bg-color)
                             :graph-line t :graph-size 1 :graph-fill t))))
    (if (and (integerp num) (>= num 0))
        (let ((shapes (pic-digit-shapes numb-xs-ys))
              (col (pic-graphic-color color)))
          (remove nil
                  (cons bg
                        (loop for (zero digit) in (number-digit-places num ndigits)
                              for i from 0
                              unless zero
                                collect (make-instance 'graphic-object
                                                       :graph-type 'pen
                                                       :graph-points (digit-pic-points (nth digit shapes) scale
                                                                                       (/ i ndigits) (/ 1 ndigits))
                                                       :graph-color col
                                                       :graph-line t :graph-size weight :graph-fill t)))))
        (remove nil (list bg)))))

(defmethod! bpc-lib-to-pic-color ((self list) &key (weight 1))
  :icon 9112
  :initvals '(nil)
  :indoc '("list of BPCs (2nd output of BPC-LIB) or a BPC-LIB")
  :doc "Turns BPCs into graphic-objects (free shapes) for the 3rd input (graphics) of PICTURE,
each in the colour of its BPC.
All curves are scaled together into the unit square, so they keep their positions relative to each other;
higher y values are higher in the picture.
<self> a list of BPCs (or BPFs), e.g. the 2nd output of BPC-LIB, or a BPC-LIB.
<weight> line width."
  (when self
    (let* ((xs (mapcar #'x-points self))
           (ys (mapcar #'y-points self))
           (xs0 (om- xs (list-min xs)))
           (ys0 (om- ys (list-min ys)))
           (xmax (list-max xs0))
           (ymax (list-max ys0))
           (xn (if (zerop xmax) (om+ xs0 1/2) (om/ xs0 xmax)))
           (yn (om- 1 (if (zerop ymax) (om+ ys0 1/2) (om/ ys0 ymax)))))
      (mapcar #'(lambda (x y bpc)
                  (make-instance 'graphic-object
                                 :graph-type 'pen
                                 :graph-points (mat-trans (list x y))
                                 :graph-color (bpfcolor bpc)
                                 :graph-line t :graph-size weight :graph-fill t))
              xn yn self))))

(defmethod bpc-lib-to-pic-color ((self bpf-lib) &key (weight 1))
  (bpc-lib-to-pic-color (bpf-list self) :weight weight))

(defun pic-digits-test ()   ; ukryj
  "Checks number-digit-places, digits-to-pic, numb-to-pic and bpc-lib-to-pic-color; prints the result in the Listener."
  (let* ((places-ok (and (equal (number-digit-places 1234567890 11)
                                '((t 0) (nil 1) (nil 2) (nil 3) (nil 4) (nil 5) (nil 6) (nil 7) (nil 8) (nil 9) (nil 0)))
                         (equal (number-digit-places 5 3) '((t 0) (t 0) (nil 5)))
                         (equal (number-digit-places 0 3) '((t 0) (t 0) (nil 0)))
                         (equal (number-digit-places 12345 3) '((nil 3) (nil 4) (nil 5)))))
         (counter-ok (and (= (length (digits-to-pic 1234567890 11 3 2/5)) 11)
                          (eq (graph-type (first (digits-to-pic 1234567890 11 3 2/5))) 'rect)
                          (= (length (digits-to-pic -1 4 1 3/8)) 1)
                          (= (length (digits-to-pic 7 4 1 3/8 :bg-color nil)) 1)))
         (digit-ok (multiple-value-bind (p g) (numb-to-pic 5 nil '(127 255 255) 3)
                     (let ((s (om+ 1/2 (om* (nth 5 (pic-digit-shapes nil)) 3/8))))
                       (and (typep p 'picture) (= (length (graphics p)) 1)
                            (equal (graph-points g) (mat-trans (list (first s) (om- 1 (second s)))))))))
         (bpc-ok (let* ((res (bpc-lib-to-pic-color (list (simple-bpf-from-list '(0 10) '(0 5) 'bpc 0)
                                                         (simple-bpf-from-list '(5 20) '(5 10) 'bpc 0))))
                        (pts (flat (mapcar #'graph-points res))))
                   (and (= (length res) 2) (= (list-min pts) 0) (= (list-max pts) 1)))))
    (om-print (format nil "pic-digits-test: digit places ~A, digits-to-pic ~A, numb-to-pic ~A, bpc-lib-to-pic-color ~A"
                      (if places-ok "OK" "ERROR") (if counter-ok "OK" "ERROR")
                      (if digit-ok "OK" "ERROR") (if bpc-ok "OK" "ERROR")))
    (and places-ok counter-ok digit-ok bpc-ok)))
