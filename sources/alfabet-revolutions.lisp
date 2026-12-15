(in-package :om)

;;; ==========================================================================
;;;  alfabet-revolutions.lisp  -  Alfabet Revolutions: spirala 12 (Alfabet Torunski)
;;;
;;;  Nowy model liter (13.12.2026), obok starej spirali 132 z tension-spiral.lisp - pudelek
;;;  obu modeli nie wolno mieszac. Jeden obrot spirali = 12 tension (12 poltonow fundamentu
;;;  = 360 st. barwy); 22 litery co 12/22 tension; grot litery k = kotwica + 12k/22,
;;;  kotwica A = 122 7/11 (*revolutions-anchor*). Biegun 2 = litera naprzeciw (k + 11)
;;;  = grot +/- 6 tension (tryton, barwa dopelniajaca).
;;;  Walec postawiony pionowo: w rzucie (t mod 12) litera, barwa i fundament,
;;;  w pionie (pietra co 12) gestosc harmonii (ile dzwiekow w C3-B3).
;;;  Losowanie: biegun (wagi 1 : 0.7) -> pietro ze wszystkich pieter 0..285 (Gauss 100/24,
;;;  rownomiernie albo krzywa) -> przesuniecie od grotu (Gauss bez przycinania, sigma 0.5;
;;;  rownomiernie +/- width; krzywa) -> sprawdzenie tmin..tmax; wynik spoza = cale losowanie
;;;  od nowa, bez limitu prob. Przed losowaniem liczona szansa przyjecia proby - zawsze
;;;  w Listenerze; ponizej 1 na milion - okno bledu OM i przerwanie liczenia.
;;;  System liter korzysta z systemu harmonicznego zawsze z n-harm 3, toler 2, zakres (2100 10800).
;;;  Plik laduje sie przed tension-spiral.lisp i utils.lisp: ich funkcje i stale tylko w cialach funkcji.
;;; ==========================================================================

(defparameter *revolutions-anchor* 1349/11)    ; grot litery A = 122 7/11 tension (kotwica ostateczna, 12.12.2026)

(defparameter *revolutions-min-chance* 1d-6)   ; prog szansy przyjecia proby: ponizej - blad i przerwanie

(defparameter *revolutions-note-names* '("C" "C#" "D" "Eb" "E" "F" "F#" "G" "Ab" "A" "Bb" "B"))

;;; --------------------------- geometria ------------------------------------

(defun revolutions-matrix ()   ; ukryj
  "Matrix of the letter system: always n-harm 3, toler 2, range 2100..10800."
  (spiral-matrix 2 3 '(2100 10800)))

(defun revolutions-d (x)   ; ukryj
  (float x 1d0))

(defun revolutions-round (x)   ; ukryj
  "Nearest integer, halves up (like Math.round in JS; CL round rounds halves to even)."
  (values (floor (+ x 1/2))))

(defun revolutions-grot (k)   ; ukryj
  "Arrowhead (pole 1) of the letter K (0..21) in the anchor turn: anchor + 12k/22, exact (a ratio)."
  (+ *revolutions-anchor* (* k 6/11)))

(defun revolutions-pole-2 (k)   ; ukryj
  "Pole 2 of the letter K in the anchor turn: the arrowhead +/- 6 = the arrowhead of the opposite letter."
  (let ((g (revolutions-grot k)))
    (if (< k 11) (+ g 6) (- g 6))))

(defun revolutions-letter-k (tension)   ; ukryj
  "Letter of a tension, counted exactly (on rationals): the nearest arrowhead; exactly halfway - the higher letter.
Returns the index k without mod 22 (its arrowhead anchor + 6k/11 lies on the floor of the tension)
and the offset tension - arrowhead (a ratio)."
  (let* ((tr (rational tension))
         (k (floor (+ (* (- tr *revolutions-anchor*) 11/6) 1/2))))
    (values k (- tr (+ *revolutions-anchor* (* k 6/11))))))

(defun revolutions-hue (tension)   ; ukryj
  "Hue (degrees) of a tension: the hue of A at the anchor, 30 degrees less per tension (one turn of 12 = 360)."
  (mod (- (spiral-letter-hue 0) (* 30d0 (- (float tension 1d0) (float *revolutions-anchor* 1d0)))) 360d0))

(defun revolutions-in-turn (tension)   ; ukryj
  "Tension moved into the anchor turn: anchor + ((t - anchor) mod 12)."
  (+ *revolutions-anchor* (mod (- (rational tension) *revolutions-anchor*) 12)))

(defun revolutions-floors (p &optional (lo 0) (hi 285))   ; ukryj
  "All positions P + 12m (floors of the spiral of 12) in LO..HI, ascending, exact (ratios)."
  (let ((pr (rational p)))
    (loop for m from (ceiling (- lo pr) 12) to (floor (- hi pr) 12)
          collect (+ pr (* 12 m)))))

(defun revolutions-fundamental (tension)   ; ukryj
  "Pitch class name of the fundamental of a tension rounded to whole tension (108 - t), e.g. 132 -> C."
  (nth (mod (- 108 (revolutions-round tension)) 12) *revolutions-note-names*))

;;; --------------------------- rozklady -------------------------------------

(defun revolutions-floor-weights (fl floors center sigma)   ; ukryj
  "Weights of the floors FL: FLOORS nil or :gauss - normal curve around CENTER with SIGMA (tension),
:uniform (or t) - all 1, a BPF or two lists ((tension ...) (weight ...)) - the curve value (negative = 0)."
  (cond ((or (null floors) (eq floors :gauss))
         (let ((c (float center 1d0)) (s (float sigma 1d0)))
           (if (<= s 0)
               (let ((dmin (loop for f in fl minimize (abs (- (float f 1d0) c)))))
                 (mapcar #'(lambda (f) (if (<= (- (abs (- (float f 1d0) c)) dmin) 1d-9) 1d0 0d0)) fl))
               (mapcar #'(lambda (f) (exp (- (/ (expt (- (float f 1d0) c) 2) (* 2 s s))))) fl))))
        ((or (eq floors :uniform) (eq floors t)) (make-list (length fl) :initial-element 1d0))
        (t (mapcar #'(lambda (f) (max 0d0 (float (spiral-curve-at floors (float f 1d0)) 1d0))) fl))))

(defun revolutions-check-mode (box key value)   ; ukryj
  "Error window for a mode that is neither nil, :gauss, :uniform, a BPF nor two lists."
  (unless (or (member value '(nil t :gauss :uniform)) (typep value 'bpf) (consp value))
    (om-message-abort (format nil "~a: unknown ~a ~s - use :gauss, :uniform or a BPF" box key value))))

(defun revolutions-plan (poles weights floors center sigma)   ; ukryj
  "For every pole with a non-zero weight and a floor of non-zero weight in 0..285:
(pole-number pole-weight floors floor-weights); pole weights normalised over these poles,
floor weights within each pole (hierarchy: first the pole, then its floor)."
  (let* ((rows (loop for p in poles
                     for i from 1
                     for w = (max 0d0 (float (or (nth (1- i) weights) 0) 1d0))
                     for fl = (revolutions-floors p)
                     for fw = (and fl (revolutions-floor-weights fl floors center sigma))
                     for fsum = (reduce #'+ fw)
                     when (and (> w 0) (> fsum 0))
                       collect (list i w fl (mapcar #'(lambda (x) (/ x fsum)) fw))))
         (tot (reduce #'+ rows :key #'second)))
    (dolist (r rows rows)
      (setf (second r) (/ (second r) tot)))))

(defun revolutions-curve-points (curve)   ; ukryj
  "Points ((x y) ...) of a BPF or of two lists ((x ...) (y ...)), sorted by x."
  (if (typep curve 'bpf)
      (mapcar #'list (x-points curve) (y-points curve))
      (sort (mapcar #'list (first curve) (second curve)) #'< :key #'first)))

(defun revolutions-curve-spec (curve width)   ; ukryj
  "Offset distribution from a curve: its x range stretched to -width..+width, y = weights (negative = 0).
Returns (:curve segments total), a segment = (a b ya yb area); a flat, empty or zero curve = uniform."
  (let* ((w (max 0d0 (float width 1d0)))
         (pts (revolutions-curve-points curve))
         (x0 (and pts (float (first (first pts)) 1d0)))
         (x1 (and pts (float (first (car (last pts))) 1d0))))
    (if (or (<= w 0) (null (cdr pts)) (= x0 x1))
        (list :uniform w)
        (let* ((scale (/ (* 2 w) (- x1 x0)))
               (segs (loop for (p q) on pts
                           while q
                           nconc (let ((a (- (* (- (float (first p) 1d0) x0) scale) w))
                                       (b (- (* (- (float (first q) 1d0) x0) scale) w))
                                       (ya (max 0d0 (float (second p) 1d0)))
                                       (yb (max 0d0 (float (second q) 1d0))))
                                   (when (> b a)
                                     (list (list a b ya yb (* (- b a) (+ ya yb) 0.5d0)))))))
               (total (reduce #'+ segs :key #'fifth)))
          (if (<= total 0) (list :uniform w) (list :curve segs total))))))

(defun revolutions-offset-spec (offset sigma width)   ; ukryj
  "Offset distribution: (:gauss sigma) for OFFSET nil or :gauss, (:uniform width), or a curve (BPF or two lists)."
  (cond ((or (null offset) (eq offset :gauss)) (list :gauss (max 0d0 (float sigma 1d0))))
        ((eq offset :uniform) (list :uniform (max 0d0 (float width 1d0))))
        (t (revolutions-curve-spec offset width))))

(defun revolutions-gauss ()   ; ukryj
  "Standard normal number (Box-Muller)."
  (let ((u1 (max 1d-300 (random 1d0)))
        (u2 (random 1d0)))
    (* (sqrt (* -2d0 (log u1))) (cos (* 2d0 pi u2)))))

(defun revolutions-linear-quantile (ya yb v)   ; ukryj
  "Position 0..1 in a segment whose density goes linearly from YA to YB, for the probability V (0..1)."
  (if (< (abs (- yb ya)) 1d-12)
      v
      (/ (- (sqrt (max 0d0 (+ (* ya ya) (* v (- (* yb yb) (* ya ya)))))) ya) (- yb ya))))

(defun revolutions-sample-offset (spec)   ; ukryj
  "Random offset from the distribution SPEC (no clipping)."
  (ecase (first spec)
    (:gauss (let ((s (second spec))) (if (<= s 0) 0d0 (* s (revolutions-gauss)))))
    (:uniform (let ((w (second spec))) (if (<= w 0) 0d0 (- (random (* 2 w)) w))))
    (:curve (let* ((segs (second spec))
                   (u (random (third spec)))
                   (acc 0d0))
              (dolist (sg segs (second (car (last segs))))
                (destructuring-bind (a b ya yb area) sg
                  (if (and (> area 0) (< u (+ acc area)))
                      (return (+ a (* (- b a) (revolutions-linear-quantile ya yb (/ (- u acc) area)))))
                      (incf acc area))))))))

(defun revolutions-erfc (x)   ; ukryj
  "Complementary error function (Numerical Recipes erfcc, relative error below 1.2e-7, also in the tails)."
  (let* ((z (abs (float x 1d0)))
         (tt (/ 1d0 (+ 1d0 (* 0.5d0 z))))
         (poly (let ((acc 0d0))
                 (dolist (c '(0.17087277d0 -0.82215223d0 1.48851587d0 -1.13520398d0 0.27886807d0
                              -0.18628806d0 0.09678418d0 0.37409196d0 1.00002368d0 -1.26551223d0)
                            acc)
                   (setf acc (+ c (* tt acc))))))
         (ans (* tt (exp (+ (- (* z z)) poly)))))
    (if (>= x 0) ans (- 2d0 ans))))

(defun revolutions-upper-tail (x)   ; ukryj
  "P(Z > x) for the standard normal Z."
  (* 0.5d0 (revolutions-erfc (/ x (sqrt 2d0)))))

(defun revolutions-gauss-mass (a b s)   ; ukryj
  "Mass of the normal distribution N(0, S) in A..B, tails computed without cancellation."
  (cond ((> a b) 0d0)
        ((<= s 0) (if (<= a 0 b) 1d0 0d0))
        (t (let ((a (/ a s)) (b (/ b s)))
             (max 0d0 (cond ((>= a 0) (- (revolutions-upper-tail a) (revolutions-upper-tail b)))
                            ((<= b 0) (- (revolutions-upper-tail (- b)) (revolutions-upper-tail (- a))))
                            (t (- 1d0 (revolutions-upper-tail (- a)) (revolutions-upper-tail b)))))))))

(defun revolutions-offset-mass (spec a b)   ; ukryj
  "Probability that an offset from SPEC lies in A..B."
  (ecase (first spec)
    (:gauss (revolutions-gauss-mass a b (second spec)))
    (:uniform (let ((w (second spec)))
                (cond ((> a b) 0d0)
                      ((<= w 0) (if (<= a 0 b) 1d0 0d0))
                      (t (/ (max 0d0 (- (min b w) (max a (- w)))) (* 2 w))))))
    (:curve (/ (loop for sg in (second spec)
                     sum (destructuring-bind (sa sb ya yb area) sg
                           (declare (ignore area))
                           (let ((lo (max a sa)) (hi (min b sb)))
                             (if (> hi lo)
                                 (flet ((y (x) (+ ya (* (- yb ya) (/ (- x sa) (- sb sa))))))
                                   (* (- hi lo) 0.5d0 (+ (y lo) (y hi))))
                                 0d0))))
               (third spec)))))

;;; --------------------------- losowanie ------------------------------------

(defun revolutions-chance (plan spec tmin tmax)   ; ukryj
  "Chance that one try (pole, floor, offset) lands in TMIN..TMAX."
  (loop for (nil pw fl fw) in plan
        sum (* pw (loop for f in fl
                        for w in fw
                        sum (* w (revolutions-offset-mass spec (- tmin f) (- tmax f)))))))

(defun revolutions-draw (plan spec tmin tmax)   ; ukryj
  "One accepted try: (values drawn-tension pole-number offset), drawn = pole on its floor + offset, in TMIN..TMAX.
A try outside is dropped and the whole try (pole, floor, offset) is repeated, with no limit -
call only after checking the chance (revolutions-chance)."
  (let ((pws (mapcar #'second plan)))
    (loop
      (let* ((row (nth (spiral-pick-index pws) plan))
             (f (float (nth (spiral-pick-index (fourth row)) (third row)) 1d0))
             (off (revolutions-sample-offset spec))
             (x (+ f off)))
        (when (<= tmin x tmax)
          (return (values x (first row) off)))))))

(defun revolutions-tmin (x)   ; ukryj
  (max 0d0 (float (or x 0) 1d0)))

(defun revolutions-tmax (x)   ; ukryj
  (min 285d0 (float (or x 285) 1d0)))

(defun revolutions-sci (x)   ; ukryj
  "X in scientific notation, e.g. 1.28e-10."
  (let* ((e (floor (log x 10d0)))
         (m (/ x (expt 10d0 e))))
    (when (>= m 9.995d0) (setf m (/ m 10) e (1+ e)))
    (format nil "~,2Fe~D" m e)))

(defun revolutions-chance-string (c)   ; ukryj
  "E.g. 36% (about 2.8 tries per value) or 1.28e-10 (about 7.84e9 tries per value)."
  (cond ((<= c 1d-30) "0 (practically never)")
        ((>= c 0.001d0)
         (format nil "~a% (about ~,1F tries per value)"
                 (if (>= c 0.1d0) (round (* 100 c)) (format nil "~,1F" (* 100 c)))
                 (/ 1d0 c)))
        (t (format nil "~a (about ~a tries per value)" (revolutions-sci c) (revolutions-sci (/ 1d0 c))))))

(defun revolutions-low-chances (chances)   ; ukryj
  "Numbers (from 1) of the chances below *revolutions-min-chance*."
  (loop for c in chances
        for i from 1
        when (< c *revolutions-min-chance*) collect i))

(defun revolutions-abort (box what c)   ; ukryj
  "Error window of OM and abort of the whole evaluation (nothing is drawn)."
  (om-message-abort
   (format nil "~a: ~aacceptance chance ~a is below 1 in a million - nothing was drawn.~%~
Widen <tmin>..<tmax>, raise <tension-sigma> or <width>, change <floors> (<floor-center>, <floor-sigma>) or the letter."
           box what (revolutions-chance-string c))))

(defun revolutions-pick (box poles weights offset tension-sigma width floors floor-center floor-sigma tmin tmax)   ; ukryj
  "Common part of pick-pole-tension-revolutions and pole-chord-revolutions: chance in the Listener,
error window below the threshold, otherwise (values drawn-tension pole-number offset)."
  (revolutions-check-mode box "<floors>" floors)
  (revolutions-check-mode box "<offset>" offset)
  (let* ((plan (revolutions-plan poles (or weights '(1 0.7)) floors (or floor-center 100) (or floor-sigma 24)))
         (spec (revolutions-offset-spec offset (or tension-sigma 0.5) (or width 1)))
         (lo (revolutions-tmin tmin))
         (hi (revolutions-tmax tmax))
         (c (if (> lo hi) 0d0 (revolutions-chance plan spec lo hi))))
    (om-print (format nil "~a: acceptance chance ~a" box (revolutions-chance-string c)))
    (when (< c *revolutions-min-chance*)
      (revolutions-abort box "" c))
    (revolutions-draw plan spec lo hi)))

(defun revolutions-pattern-tension (tt x off pat tmin tmax &optional (shift 0))   ; ukryj
  "With PAT (steps from resolve-tension-pattern): the rounded tension TT moved to the nearest tension of the pattern
counted from the drawn pole on its floor plus SHIFT (X - OFF + SHIFT, rounded), within TMIN..TMAX
(the lower one when two are equally near). When no tension of the pattern lies in TMIN..TMAX - the nearest one
in 0..285 (the pattern wins over the range; a line in the Listener); none in 0..285 either - error window.
TT unchanged only without PAT."
  (if (null pat)
      tt
      (let* ((anchor (revolutions-round (+ (- x off) (or shift 0))))
             (ps (tension-pattern-set anchor pat (ceiling tmin) (floor tmax))))
        (if ps
            (nearest-tension ps tt)
            (let* ((all (or (tension-pattern-set anchor pat 0 285)
                            (om-message-abort (format nil "tension pattern ~a from ~a: no tension of the pattern in 0..285" pat anchor))))
                   (r (nearest-tension all tt)))
              (om-print (format nil "no tension of the pattern in ~a..~a - ~a moved to ~a (outside the range)" tmin tmax tt r)
                        "tension pattern:")
              r)))))

;;; --------------------------- pudelka: litery ------------------------------

(defmethod! letter-tension-poles-revolutions ((letter t) &key (weights '(1 0.7)))
  :icon 9123
  :numouts 5
  :initvals '("A")
  :indoc '("letter (e.g. \"A\", \"S\", \"Z\") or a list of letters")
  :outdoc '("tension poles (pole-1 pole-2) in the anchor turn" "pole weights" "pole hues in degrees"
            "matrix notes for the poles (midicents)"
            "poles on all floors of the spiral ((pole-1 ...) (pole-2 ...))")
  :doc "Compass needle of a letter on the spiral of 12 (Alfabet Revolutions).
One turn of the spiral = 12 tension (12 semitones of the fundamental = 360 deg. of hue); the 22 letters lie
every 12/22 tension, the arrowhead (pole 1) of letter k at anchor + 12k/22, anchor = 122 7/11 (letter A).
Pole 2 = the opposite letter (k + 11), the arrowhead +/- 6 tension: a tritone and the complementary hue.
Output 1: the poles in the anchor turn 122 7/11 .. 134 7/11 (fractions),
e.g. A -> (122.64 128.64), S -> (131.91 125.91).
Output 2: pole weights <weights> (default 1 and 0.7). Output 3: hues of the poles.
Output 4: matrix notes (n-harm 3, toler 2, range 2100..10800) for the poles of output 1 rounded to whole tension.
Output 5: every pole on all floors of the spiral - the pole + k*12 within the matrix (0..285);
a floor higher = the same letter, hue and fundamental class, another density of harmony.
For a list of letters every output is a list of results.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (if (and (listp letter) letter)
      (let ((r (mapcar #'(lambda (l) (multiple-value-list (letter-tension-poles-revolutions l :weights weights)))
                       letter)))
        (values (mapcar #'first r) (mapcar #'second r) (mapcar #'third r) (mapcar #'fourth r) (mapcar #'fifth r)))
      (let* ((k (spiral-letter-index letter))
             (poles (list (revolutions-grot k) (revolutions-pole-2 k)))
             (matrix (revolutions-matrix))
             (h (spiral-letter-hue k)))
        (values (mapcar #'revolutions-d poles)
                (or weights '(1 0.7))
                (list h (mod (+ h 180d0) 360d0))
                (mapcar #'(lambda (p) (copy-list (nth (revolutions-round p) matrix))) poles)
                (mapcar #'(lambda (p) (mapcar #'revolutions-d (revolutions-floors p))) poles)))))

(defmethod! tension->letter-revolutions ((tension t))
  :icon 9123
  :numouts 5
  :initvals '(132)
  :indoc '("tension (a number or a list)")
  :outdoc '("letter (nearest arrowhead - pole 1)" "offset: tension - arrowhead of this letter"
            "letter whose pole 2 lies nearest" "tension hue in degrees" "tension moved into the anchor turn")
  :doc "Inverse of LETTER-TENSION-POLES-REVOLUTIONS: the letter of a tension on the spiral of 12 (Alfabet Revolutions).
Output 1: the letter whose arrowhead (pole 1) lies nearest, counted from the tension before any rounding;
the letter depends only on the place in the turn (t mod 12), so it is the same on every floor.
Exactly halfway between two arrowheads the higher letter wins: with the anchor 122 7/11 only the whole
tensions 124 + 12m (C|D -> D) and 130 + 12m (N|O -> O) lie halfway.
Output 2: the offset tension - arrowhead of this letter (at most +/- 3/11 = 0.27 tension).
Output 3: the letter whose pole 2 lies nearest (the opposite letter). Output 4: the hue (tension-hue-revolutions).
Output 5: the tension moved into the anchor turn 122 7/11 .. 134 7/11: anchor + ((t - anchor) mod 12), e.g. 60 -> 132.
E.g. 132 -> S +0.09, 60 -> S +0.09 (C3-G3, fundamental C2), 123 -> B -0.18, 122 -> Z -0.09, 127 -> I 0.
For a list of tensions every output is a list.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (if (listp tension)
      (let ((r (mapcar #'(lambda (x) (multiple-value-list (tension->letter-revolutions x))) tension)))
        (values (mapcar #'first r) (mapcar #'second r) (mapcar #'third r) (mapcar #'fourth r) (mapcar #'fifth r)))
      (multiple-value-bind (k off) (revolutions-letter-k tension)
        (values (string (char *spiral-letters* (mod k 22)))
                (revolutions-d off)
                (string (char *spiral-letters* (mod (+ k 11) 22)))
                (revolutions-hue tension)
                (revolutions-d (revolutions-in-turn tension))))))

(defmethod! tension-hue-revolutions ((tension t))
  :icon 9123
  :initvals '(132)
  :indoc '("tension (a number or a list)")
  :doc "Hue (degrees 0..360) of a tension on the spiral of 12 (Alfabet Revolutions): the hue of letter A (352.8 deg.)
at the anchor 122 7/11, 30 deg. less per tension (one turn of 12 tension = 360 deg.), the same on every floor.
The arrowhead of every letter has the letter's hue. For a list of tensions a list.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (if (listp tension) (mapcar #'revolutions-hue tension) (revolutions-hue tension)))

(defmethod! spiral-letters-table-revolutions ()
  :icon 9123
  :doc "Table of the 22 letters on the spiral of 12 (Alfabet Revolutions), one row per letter:
(letter arrowhead pole-2 hue fundamental) - arrowhead and pole 2 in the anchor turn 122 7/11 .. 134 7/11,
hue in degrees (rounded), fundamental = the pitch class of the arrowhead rounded to whole tension (108 - t),
the same on every floor (e.g. A: A, S: C, T: C). Also printed in the Listener.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (let ((rows (loop for k from 0 below 22
                    collect (list (string (char *spiral-letters* k))
                                  (revolutions-d (revolutions-grot k))
                                  (revolutions-d (revolutions-pole-2 k))
                                  (round (spiral-letter-hue k))
                                  (revolutions-fundamental (revolutions-grot k))))))
    (om-print (format nil "Alfabet Revolutions: spiral of 12, anchor A = 122 7/11~%~{~{~A: ~,3F -> ~,3F  (~A deg., fundamental ~A)~}~^~%~}"
                      rows))
    rows))

;;; --------------------------- pudelka: losowanie ---------------------------

(defmethod! pick-pole-tension-revolutions ((poles list) &key (weights '(1 0.7)) (offset nil) (tension-sigma 0.5) (width 1)
                                                      (floors nil) (floor-center 100) (floor-sigma 24) (tmin 0) (tmax 285)
                                                      (pattern nil) (pattern-shift 0))
  :icon 9123
  :numouts 4
  :initvals '((122.63636 128.63636))
  :indoc '("tension poles (pole-1 pole-2), e.g. from letter-tension-poles-revolutions")
  :outdoc '("tension (whole number, matrix index)" "pole number (1 or 2)" "offset from the pole (tension)"
            "drawn tension (fraction)")
  :doc "Draws a tension around the poles of a letter on the spiral of 12 (Alfabet Revolutions):
1. a pole with the weights <weights> (default 1 and 0.7),
2. a floor of this pole from all its floors 0..285 (pole + k*12; the same letter and hue, another density of harmony):
   <floors> nil or :gauss (default) - normal curve over tension around <floor-center> (default 100)
   with <floor-sigma> (default 24); :uniform - all floors equally; a BPF (x = tension, y = weight)
   or two lists ((tension ...) (weight ...)) - the weight of a floor read from the curve at its tension,
3. an offset from the pole: <offset> nil or :gauss (default) - normal distribution with <tension-sigma>
   (in tension, default 0.5), not clipped; :uniform - evenly in +/- <width> (default 1);
   a BPF or two lists - the shape of the distribution, its x range stretched to -width..+width,
4. the result must lie in <tmin>..<tmax> (default 0..285, within 0..285); otherwise the whole draw
   (pole, floor, offset) is repeated, with no limit of tries.
Before drawing the chance of a try to be accepted is computed and printed in the Listener;
below 1 in a million an error window aborts the whole evaluation (nothing is drawn).
Output 1: the tension rounded to a whole number (matrix index), output 2: the pole (1 or 2),
output 3: the offset from the pole on its floor (a fraction), output 4: the drawn tension (a fraction) -
it gives the letter and the hue exactly (tension->letter-revolutions), output 1 gives the harmony.
<pattern> - steps between allowed tensions, repeated up and down from the drawn pole on its floor rounded
to a whole number, e.g. (2 1 4) for A (pole 1 122 7/11 -> 123): ... 116 118 119 123 125 126 130 132 133 ...;
:random - random steps adding up to 7 or 19, (:random o) - up to 7 + 12*o (the pattern is printed in the Listener).
It works at the end, on the rounded tension: the whole-number tension moves to the nearest tension of the pattern
within <tmin>..<tmax> (the lower one when two are equally near; when none lies in <tmin>..<tmax> - the nearest one
in 0..285, outside the range: the pattern decides, a line in the Listener); the drawn tension (fraction) and the offset
stay as drawn, so the letter and the hue do not change - only the harmony.
<pattern-shift> - shifts the pattern against the drawn pole (in tension, default 0; positive - towards higher
tension, i.e. a lower fundamental); added to the drawn pole before rounding, so a fraction counts
(A, pole 122 7/11: -0.2 -> 122, -0.1 -> 123); e.g. A with (2 1 4) and 1: 124 126 127 131 ... instead of 123 125 126 130 ...
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (multiple-value-bind (x pole off)
      (revolutions-pick "pick-pole-tension-revolutions" poles weights offset tension-sigma width
                        floors floor-center floor-sigma tmin tmax)
    (values (revolutions-pattern-tension (revolutions-round x) x off (resolve-tension-pattern pattern)
                                         (revolutions-tmin tmin) (revolutions-tmax tmax) pattern-shift)
            pole off x)))

(defmethod! pole-chord-revolutions ((letter t) (n integer) &key (pole-weights '(1 0.7)) (offset nil) (tension-sigma 0.5) (width 1)
                                    (floors nil) (floor-center 100) (floor-sigma 24) (tmin 0) (tmax 285)
                                    (center 6000) (sigma 1200) (weights :normal) (band 1) (pattern nil) (pattern-shift 0))
  :icon 9123
  :numouts 5
  :initvals '("A" 5)
  :indoc '("letter" "number of notes")
  :outdoc '("list of midic" "tension (whole number, matrix index)" "pole number (1 or 2)" "offset from the pole"
            "drawn tension (fraction)")
  :doc "One list of midic of a letter on the spiral of 12 (Alfabet Revolutions): a tension drawn as in
pick-pole-tension-revolutions (<pole-weights> <floors> <floor-center> <floor-sigma> <offset> <tension-sigma> <width>
<tmin> <tmax>, the chance printed in the Listener), the matrix list of midic for this tension rounded to a whole
number (n-harm 3, toler 2, range 2100..10800) and from it <n> notes picked with register weights
(<weights> :normal with <center> and <sigma> in midicents, :pascal or a list of weights; <band> - as in gauss-pick-pitches).
<pattern> <pattern-shift> - allowed tensions, as in pick-pole-tension-revolutions: works at the end, on the rounded tension
(the matrix list of midic is taken for the tension of the pattern; the letter and the hue stay as drawn).
Outputs 2-5 as outputs 1-4 of pick-pole-tension-revolutions.
Call it in a loop (e.g. omloop, mapcar) to get a sequence of lists of midic.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (let ((k (spiral-letter-index letter)))
    (multiple-value-bind (x pole off)
        (revolutions-pick "pole-chord-revolutions" (list (revolutions-grot k) (revolutions-pole-2 k)) pole-weights
                          offset tension-sigma width floors floor-center floor-sigma tmin tmax)
      (let ((tt (revolutions-pattern-tension (revolutions-round x) x off (resolve-tension-pattern pattern)
                                             (revolutions-tmin tmin) (revolutions-tmax tmax) pattern-shift)))
        (values (gauss-pick-pitches (nth tt (revolutions-matrix)) n
                                    :center (or center 6000) :sigma (or sigma 1200) :weights (or weights :normal)
                                    :band band)
                tt pole off x)))))

;;; Wartosci zmieniane w czasie (pole-chord-seq-revolutions: :pattern i :dur): ((ms wartosc) ...) -
;;; od czasu ms (onset akordu) obowiazuje wartosc; przed pierwszym czasem - pierwsza wartosc.

(defun revolutions-time-list-p (x)   ; ukryj
  "True for a list of pairs ((ms value) ...), e.g. ((0 (2 1 4)) (8000 (7)))."
  (and (consp x)
       (every #'(lambda (e) (and (consp e) (realp (first e)) (consp (cdr e)) (null (cddr e)))) x)))

(defun revolutions-time-segments (x)   ; ukryj
  "Pairs ((ms value) ...) sorted by ms."
  (sort (mapcar #'copy-list x) #'< :key #'first))

(defun revolutions-time-value (segs onset)   ; ukryj
  "Value of the last pair of SEGS (sorted) with ms <= ONSET; before the first ms - the first value."
  (let ((v (second (first segs))))
    (dolist (sg segs v)
      (if (<= (first sg) onset) (setf v (second sg)) (return v)))))

(defun revolutions-onsets-durs (dur n box)   ; ukryj
  "Onsets and durations (ms, whole numbers) of N chords: DUR a number (every DUR ms) or pairs ((ms dur) ...) -
from that time on chords every dur ms. Error window for a duration below 1 ms."
  (let ((segs (if (revolutions-time-list-p dur) (revolutions-time-segments dur) nil))
        (tm 0) (ons nil) (ds nil))
    (dotimes (i n)
      (let ((d (round (if segs (revolutions-time-value segs tm) (or dur 1000)))))
        (when (< d 1)
          (om-message-abort (format nil "~a: <dur> ~a at ~a ms - durations must be at least 1 ms" box d tm)))
        (push tm ons) (push d ds) (incf tm d)))
    (values (nreverse ons) (nreverse ds))))

(defun revolutions-chord-patterns (pattern onsets)   ; ukryj
  "Pattern of every chord (resolved steps or nil): PATTERN as in resolve-tension-pattern (one for the whole run,
a random one drawn once) or pairs ((ms pattern) ...) - from that onset on (a random one drawn once for its segment)."
  (if (revolutions-time-list-p pattern)
      (let ((segs (mapcar #'(lambda (sg)
                              (let ((pat (resolve-tension-pattern (second sg))))
                                (om-print (format nil "from ~a ms: ~a" (first sg) (or pat "no pattern")) "tension pattern")
                                (list (first sg) pat)))
                          (revolutions-time-segments pattern))))
        (mapcar #'(lambda (o) (revolutions-time-value segs o)) onsets))
      (let ((pat (resolve-tension-pattern pattern)))
        (mapcar #'(lambda (o) (declare (ignore o)) pat) onsets))))

(defmethod! pole-chord-seq-revolutions ((letter t) (n-chords integer) &key (n 5) (center 6000) (sigma 1200)
                                        (pole-weight nil) (width 1) (offset nil) (tension-sigma 0.5)
                                        (floors nil) (floor-center 100) (floor-sigma 24) (tmin 0) (tmax 285)
                                        (weights :normal) (band 1) (dur 1000) (vel 80) (pattern nil) (pattern-shift 0))
  :icon 9123
  :numouts 3
  :initvals '("A" 16)
  :indoc '("letter" "number of chords")
  :outdoc '("chord-seq" "bpc-lib: center, band center +/- band*sigma, notes" "chord parameters"
            "BPFs after reduction: (pole-weight center sigma n offset velocity)" "band limits of the whole run (from to)"
            "chord-seq of the full matrix lists of midic for the drawn tensions")
  :doc "A sequence of <n-chords> chords of a letter on the spiral of 12 (Alfabet Revolutions), like
pole-chord-revolutions in a loop, every <dur> ms (default 1000; the duration of the chords too).
<dur> can also change in time: pairs ((ms dur) ...), e.g. ((0 1000) (8000 500) (16000 250)) - from 8000 ms on
chords every 500 ms, from 16000 ms every 250 ms (a pair counts from the first chord whose onset reaches its time;
before the first time - the first value). Durations rounded to whole ms. The number of chords stays <n-chords>;
lists and BPFs of the other parameters still go by chord numbers, not by time.
Each of <n> <center> <sigma> <pole-weight> <width> <tension-sigma> <floor-center> <floor-sigma> <tmin> <tmax> <vel>
can be a number (constant), a list (one per chord, the last value repeated) or a BPF (sampled evenly from the
first to the last x), e.g. a rising <floor-center> - harmony getting denser through the whole film.
<offset> and <floors> (modes and their curves) are one for the whole run.
<pole-weight> - weight of pole 1 (0..1, pole 2 gets 1 - weight); nil = 1 and 0.7; or a list of pairs ((0.8 0.2) ...).
<center>, <sigma> in midicents, <n> rounded, at least 1; <vel> rounded to 1..127.
<pattern> - allowed tensions, as in pick-pole-tension-revolutions (steps counted from the pole drawn for each chord,
on its floor, rounded): works at the end, on the rounded tension - the letter and the hue stay as drawn;
a random pattern (:random, (:random o)) is drawn once for the whole sequence and printed in the Listener.
<pattern> can also change in time: pairs ((ms pattern) ...), e.g. ((0 (2 1 4)) (8000 (7)) (16000 :random) (24000 nil)) -
from the chord with onset 8000 ms on the pattern (7), from 16000 ms a random one (drawn once for this segment),
from 24000 ms no pattern; before the first time - the first pattern. Every segment is printed in the Listener.
<pattern-shift> - the pattern shifted against the pole, as in pick-pole-tension-revolutions; a number, a list
(one per chord) or a BPF, like <vel>.
Before drawing the chance of acceptance of every chord is printed in the Listener (one line per chord);
when any chord is below 1 in a million, an error window lists these chords and aborts - nothing is drawn.
Output 3: a list (center sigma n notes-in-chord (band from to) (ambitus from to) weights tension pole offset drawn)
for every chord: tension - whole number (matrix index, 8th element), offset - from the pole on its floor,
drawn - the drawn tension (fraction, 11th element; it gives the letter and hue, e.g. for chseq->tension-text-revolutions).
Output 4 (optional - add with the > key, remove with <): 6 BPFs with the values of the consecutive chords
(x = chord number 0, 1, 2...): share of pole 1, center, sigma, n, offset, velocity.
Output 5 (optional): band limits of the whole run (from to) in midicents.
Output 6 (optional): chord-seq of the full matrix lists of midic for the same drawn tensions, in the same rhythm.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (revolutions-check-mode "pole-chord-seq-revolutions" "<floors>" floors)
  (revolutions-check-mode "pole-chord-seq-revolutions" "<offset>" offset)
  (let* ((box "pole-chord-seq-revolutions")
         (k (spiral-letter-index letter))
         (poles (list (revolutions-grot k) (revolutions-pole-2 k)))
         (matrix (revolutions-matrix))
         (cs (spiral-param-list (or center 6000) n-chords))
         (ss (spiral-param-list (or sigma 1200) n-chords))
         (ns (mapcar #'(lambda (x) (max 1 (round x))) (spiral-param-list (or n 5) n-chords)))
         (ws (spiral-param-list (or width 1) n-chords))
         (tss (spiral-param-list (or tension-sigma 0.5) n-chords))
         (fcs (spiral-param-list (or floor-center 100) n-chords))
         (fss (spiral-param-list (or floor-sigma 24) n-chords))
         (los (mapcar #'revolutions-tmin (spiral-param-list (or tmin 0) n-chords)))
         (his (mapcar #'revolutions-tmax (spiral-param-list (or tmax 285) n-chords)))
         (pw (if (and (consp pole-weight) (consp (first pole-weight)))
                 (loop for i from 0 below n-chords
                       collect (nth (min i (1- (length pole-weight))) pole-weight))
                 (mapcar #'(lambda (w) (if w (list (max 0 (min 1 w)) (- 1 (max 0 (min 1 w)))) '(1 0.7)))
                         (spiral-param-list pole-weight n-chords))))
         (vs (mapcar #'(lambda (v) (max 1 (min 127 (round v)))) (spiral-param-list (or vel 80) n-chords)))
         (od (multiple-value-list (revolutions-onsets-durs dur n-chords box)))
         (onsets (first od))
         (ds (second od))
         (pats (revolutions-chord-patterns pattern onsets))
         (pss (spiral-param-list (or pattern-shift 0) n-chords))
         (plans (loop for i from 0 below n-chords
                      collect (revolutions-plan poles (nth i pw) floors (nth i fcs) (nth i fss))))
         (specs (loop for i from 0 below n-chords
                      collect (revolutions-offset-spec offset (nth i tss) (nth i ws))))
         (chances (loop for i from 0 below n-chords
                        collect (if (> (nth i los) (nth i his))
                                    0d0
                                    (revolutions-chance (nth i plans) (nth i specs) (nth i los) (nth i his)))))
         (chords nil) (full nil) (params nil) (offs nil))
    (loop for c in chances
          for i from 1
          do (om-print (format nil "~a: chord ~D/~D: acceptance chance ~a" box i n-chords (revolutions-chance-string c))))
    (let ((bad (revolutions-low-chances chances)))
      (when bad
        (revolutions-abort box (format nil "chord~p ~{~D~^, ~} (of ~D): lowest " (length bad) bad n-chords)
                           (reduce #'min chances))))
    (loop for i from 0 below n-chords
          do (multiple-value-bind (x pole off) (revolutions-draw (nth i plans) (nth i specs) (nth i los) (nth i his))
               (let* ((tt (revolutions-pattern-tension (revolutions-round x) x off (nth i pats) (nth i los) (nth i his) (nth i pss)))
                      (ch (gauss-pick-pitches (nth tt matrix) (nth i ns)
                                              :center (nth i cs) :sigma (nth i ss) :weights (or weights :normal)
                                              :band band)))
                 (push ch chords)
                 (push off offs)
                 (push (copy-list (nth tt matrix)) full)
                 (push (list (round (nth i cs)) (round (nth i ss)) (nth i ns) (length ch)
                             (if band (list (round (- (nth i cs) (* band (nth i ss)))) (round (+ (nth i cs) (* band (nth i ss))))) nil)
                             (if ch (list (reduce #'min ch) (reduce #'max ch)) nil)
                             (mapcar #'(lambda (w) (/ (round (* w 100)) 100.0)) (nth i pw))
                             tt pole off x)
                       params))))
    (setf chords (nreverse chords) full (nreverse full) params (nreverse params) offs (nreverse offs))
    (let* ((seq (make-instance 'chord-seq
                               :lmidic chords
                               :lonset onsets
                               :ldur (mapcar #'(lambda (c d) (make-list (length c) :initial-element d)) chords ds)
                               :lvel (mapcar #'(lambda (c v) (make-list (length c) :initial-element v)) chords vs)))
           (nx (loop for o in onsets for c in chords append (make-list (length c) :initial-element o)))
           (ny (loop for c in chords append c))
           (lib (make-instance 'bpc-lib
                               :bpf-list (list (spiral-color-bpc onsets (mapcar #'round cs) '(0.85 0.1 0.1) "center")
                                               (spiral-color-bpc onsets (mapcar #'(lambda (c s) (round (+ c (* (or band 1) s)))) cs ss) '(0.95 0.6 0.1) "center+pas")
                                               (spiral-color-bpc onsets (mapcar #'(lambda (c s) (round (- c (* (or band 1) s)))) cs ss) '(0.95 0.6 0.1) "center-pas")
                                               (spiral-color-bpc nx ny '(0.1 0.2 0.85) "dzwieki")))))
      (values seq lib params
              (let ((xs (loop for i from 0 below n-chords collect i)))
                (list (simple-bpf-from-list xs (mapcar #'(lambda (w) (let ((tot (+ (first w) (second w))))
                                                                        (if (> tot 0) (/ (first w) (float tot)) 0.5)))
                                                       pw)
                                            'bpf 2)
                      (simple-bpf-from-list xs (mapcar #'round cs) 'bpf 0)
                      (simple-bpf-from-list xs (mapcar #'round ss) 'bpf 0)
                      (simple-bpf-from-list xs ns 'bpf 0)
                      (simple-bpf-from-list xs offs 'bpf 3)
                      (simple-bpf-from-list xs vs 'bpf 0)))
              (let ((kb (or band 1)))
                (list (round (loop for c in cs for x in ss minimize (- c (* kb x))))
                      (round (loop for c in cs for x in ss maximize (+ c (* kb x))))))
              (make-instance 'chord-seq
                             :lmidic full
                             :lonset onsets
                             :ldur (mapcar #'(lambda (c d) (make-list (length c) :initial-element d)) full ds)
                             :lvel (mapcar #'(lambda (c v) (make-list (length c) :initial-element v)) full vs))))))

;;; Pudelko z opcjonalnymi wyjsciami 4, 5 i 6 (jak pole-chord-seq: > dodaje, < usuwa).

(defclass OMBoxPoleChordSeqRevolutions (OMBoxSplit)
  ((numouts :initform 3 :accessor numouts)))

(defmethod get-boxcallclass-fun ((self (eql 'pole-chord-seq-revolutions))) 'OMBoxPoleChordSeqRevolutions)

(defmethod do-add-one-input ((self OMBoxPoleChordSeqRevolutions))
  (if (< (numouts self) 6)
      (setf (numouts self) (1+ (numouts self)))
      (om-beep))
  t)

(defmethod do-delete-one-input ((self OMBoxPoleChordSeqRevolutions))
  (if (> (numouts self) 3)
      (setf (numouts self) (1- (numouts self)))
      (om-beep))
  t)

;;; --------------------------- obraz kola (SVG) -----------------------------

(defun revolutions-svg-string (size dark font-family font-size title needles)   ; ukryj
  "SVG of one turn of the spiral of 12: ring of hues, ticks and numbers at every whole tension 123..134,
the 22 letters at their arrowheads (pole 1) and the needles to pole 2."
  (let* ((a0 (float *revolutions-anchor* 1d0))
         (c (/ size 2d0))
         (r (* size 0.33d0))
         (ring (* size 0.035d0))
         (fs (or font-size (* size 0.028d0)))
         (hh (+ size (* fs 3.2)))
         (cy (+ c (* fs 1.4)))
         (bg (if dark "rgb(18,18,20)" "rgb(255,255,255)"))
         (fg (if dark "rgb(235,230,220)" "rgb(30,30,30)"))
         (dim (if dark "rgb(120,118,112)" "rgb(150,150,150)"))
         (steps 264)
         (step (/ 12d0 steps)))
    (labels ((ang (tt) (* (/ pi 180) (+ -90 (* 30d0 (mod (- tt a0) 12d0)))))
             (px (tt rad) (+ c (* rad (cos (ang tt)))))
             (py (tt rad) (+ cy (* rad (sin (ang tt)))))
             (num (x) (substitute #\, #\. (format nil "~,2F" x))))
      (with-output-to-string (o)
        (format o "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~D ~,2F\" font-family=\"~A\">~%"
                size (round hh) size hh font-family)
        (format o "<rect width=\"100%\" height=\"100%\" fill=\"~A\"/>~%" bg)
        (when title
          (format o "<text x=\"~,2F\" y=\"~,2F\" fill=\"~A\" font-size=\"~,2F\" text-anchor=\"middle\">~A</text>~%"
                  c (* fs 1.7) fg (* fs 1.15) title))
        ;; pierscien barw jednego obrotu (12 tension)
        (loop for j from 0 below steps
              do (let* ((t0 (+ a0 (* j step)))
                        (t1 (+ t0 (* 1.05d0 step))))
                   (format o "<path d=\"M ~,2F ~,2F A ~,2F ~,2F 0 0 1 ~,2F ~,2F\" stroke=\"~A\" stroke-width=\"~,2F\" fill=\"none\"/>~%"
                           (px t0 r) (py t0 r) r r (px t1 r) (py t1 r)
                           (spiral-svg-rgb (revolutions-hue (+ t0 (* 0.5d0 step)))) ring)))
        ;; podzialka: kazde cale tension obrotu kotwicy (123..134)
        (loop for tt from 123 to 134
              do (format o "<line x1=\"~,2F\" y1=\"~,2F\" x2=\"~,2F\" y2=\"~,2F\" stroke=\"~A\" stroke-width=\"~,2F\"/>~%"
                         (px tt (- r (* ring 0.5))) (py tt (- r (* ring 0.5)))
                         (px tt (- r (* ring 1.3))) (py tt (- r (* ring 1.3)))
                         dim 1.6)
                 (format o "<text x=\"~,2F\" y=\"~,2F\" fill=\"~A\" font-size=\"~,2F\" text-anchor=\"middle\" dominant-baseline=\"middle\">~D</text>~%"
                         (px tt (- r (* ring 2.1))) (py tt (- r (* ring 2.1))) dim (* fs 0.75) tt))
        ;; igly i bieguny liter
        (let ((items (loop for k from 0 below 22
                           collect (list k (revolutions-d (revolutions-grot k)) (revolutions-d (revolutions-pole-2 k))
                                         (spiral-letter-hue k)))))
          (when needles
            (dolist (it items)
              (destructuring-bind (k p1 p2 h) it
                (declare (ignore k))
                ;; igla: polowa od bieguna 1 w barwie litery, polowa do bieguna 2 w barwie przeciwnej
                (let* ((rr (- r (* ring 2.9)))
                       (x1 (px p1 rr)) (y1 (py p1 rr)) (x2 (px p2 rr)) (y2 (py p2 rr))
                       (mx (/ (+ x1 x2) 2)) (my (/ (+ y1 y2) 2)))
                  (format o "<line x1=\"~,2F\" y1=\"~,2F\" x2=\"~,2F\" y2=\"~,2F\" stroke=\"~A\" stroke-width=\"~,2F\" stroke-opacity=\"0.6\"/>~%"
                          x1 y1 mx my (spiral-svg-rgb h) (* size 0.0025))
                  (format o "<line x1=\"~,2F\" y1=\"~,2F\" x2=\"~,2F\" y2=\"~,2F\" stroke=\"~A\" stroke-width=\"~,2F\" stroke-opacity=\"0.6\"/>~%"
                          mx my x2 y2 (spiral-svg-rgb (mod (+ h 180) 360)) (* size 0.0025))))))
          (dolist (it items)
            (destructuring-bind (k p1 p2 h) it
              ;; biegun 2 (waga 0.7): mniejsza kropka wewnatrz, barwa przeciwna
              (format o "<circle cx=\"~,2F\" cy=\"~,2F\" r=\"~,2F\" fill=\"~A\" stroke=\"~A\" stroke-width=\"~,2F\"/>~%"
                      (px p2 (- r (* ring 1.0))) (py p2 (- r (* ring 1.0))) (* ring 0.24)
                      (spiral-svg-rgb (mod (+ h 180) 360)) (spiral-svg-rgb h) (* size 0.002))
              ;; biegun 1 (waga 1): kropka na zewnatrz pierscienia, litera i grot
              (format o "<circle cx=\"~,2F\" cy=\"~,2F\" r=\"~,2F\" fill=\"~A\"/>~%"
                      (px p1 (+ r (* ring 1.0))) (py p1 (+ r (* ring 1.0))) (* ring 0.34) (spiral-svg-rgb h))
              (format o "<text x=\"~,2F\" y=\"~,2F\" fill=\"~A\" font-size=\"~,2F\" font-weight=\"bold\" text-anchor=\"middle\" dominant-baseline=\"middle\">~A</text>~%"
                      (px p1 (+ r (* ring 2.1))) (py p1 (+ r (* ring 2.1))) (spiral-svg-rgb h) fs
                      (char *spiral-letters* k))
              (format o "<text x=\"~,2F\" y=\"~,2F\" fill=\"~A\" font-size=\"~,2F\" text-anchor=\"middle\" dominant-baseline=\"middle\">~A</text>~%"
                      (px p1 (+ r (* ring 3.05))) (py p1 (+ r (* ring 3.05))) dim (* fs 0.55) (num p1)))))
        ;; legenda
        (format o "<text x=\"~,2F\" y=\"~,2F\" fill=\"~A\" font-size=\"~,2F\">jeden obrot spirali = 12 tension (pietro); kotwica: grot A = 122 7/11</text>~%"
                (* fs 0.8) (- hh (* fs 2.0)) dim (* fs 0.7))
        (format o "<text x=\"~,2F\" y=\"~,2F\" fill=\"~A\" font-size=\"~,2F\">kropka z litera - biegun 1 (waga 1), kropka wewnatrz - biegun 2 (waga 0.7)</text>~%"
                (* fs 0.8) (- hh (* fs 0.8)) dim (* fs 0.7))
        (format o "</svg>~%")))))

(defmethod! tension-spiral->svg-revolutions (&key path (size 1000) (dark t)
                                                  (font-family "Helvetica, Arial, sans-serif") (font-size nil)
                                                  (title "Alfabet Revolutions - bieguny tension liter") (needles t))
  :icon 9123
  :doc "Saves to an SVG file one turn of the spiral of 12 (Alfabet Revolutions) with the poles of the 22 letters (for the report).
Ring - hues of one turn (tension-hue-revolutions), ticks and numbers at every whole tension 123..134.
Each letter: a dot with the letter and its arrowhead outside = pole 1 (weight 1), a smaller dot
in the opposite hue inside = pole 2 (weight 0.7), the line between them = the compass needle.
<path> file; nil = file dialog. <size> side of the image in pixels. <dark> t = dark background (as in the films),
nil = white (for print). <title> heading or nil. <needles> nil = no needles.
<font-family>, <font-size> as in radar->svg. Returns the file path.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (let ((pathname (or path (om-choose-new-file-dialog :directory (def-save-directory)
                                                      :prompt "New SVG file"
                                                      :types '("SVG Files" "*.svg")))))
    (when pathname
      (with-open-file (s pathname :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string (revolutions-svg-string (or size 1000) dark (or font-family "Helvetica, Arial, sans-serif")
                                              font-size title needles)
                      s))
      (om-print (format nil "tension-spiral->svg-revolutions: saved ~A" (namestring pathname)))
      pathname)))

;;; --------------------------- tekst dla Kola tension -----------------------

(defun revolutions-text-value (x)   ; ukryj
  "Tension from a list element: a number, a row of output 3 of pole-chord-seq-revolutions (the drawn
fraction, 11th element; without it the 8th) or a list of numbers (the first)."
  (cond ((numberp x) x)
        ((and (consp x) (>= (length x) 11) (numberp (nth 10 x))) (nth 10 x))
        ((and (consp x) (>= (length x) 8) (numberp (nth 7 x))) (nth 7 x))
        ((and (consp x) (numberp (first x))) (first x))
        (t nil)))

(defun revolutions-text-number (x)   ; ukryj
  "A tension for the text: a whole number as it is, a fraction with 6 decimals."
  (if (integerp x) (format nil "~D" x) (format nil "~,6F" (float x 1d0))))

(defun revolutions-text-string (chords onsets durs vels tl)   ; ukryj
  (with-output-to-string (o)
    (format o ";; tension-text: onset(ms) midicent dur(ms) vel tension~%")
    (loop for ch in chords
          for i from 0
          for on = (or (nth i onsets) 0)
          for tt = (nth i tl)
          when tt
            do (loop for mc in ch
                     for j from 0
                     do (format o "~D  ~D  ~D  ~D  ~A~%"
                                (round on) (round mc)
                                (round (tension-text-nth j (nth i durs)))
                                (round (tension-text-nth j (nth i vels)))
                                (revolutions-text-number tt))))))

(defun revolutions-chord-tension (ch matrix)   ; ukryj
  "Lowest index of the matrix whose list of midic contains the whole chord CH (nil when none)."
  (loop for i from 0
        for m in matrix
        when (subsetp ch m :test #'=) return i))

(defmethod! chseq->tension-text-revolutions ((self chord-seq) (tensions t) &key (path nil) (ref nil))
  :icon 9123
  :initvals '(nil nil)
  :indoc '("chord-seq" "tension: a number, a list (per chord), output 3 of pole-chord-seq-revolutions or nil")
  :outdoc '("text for the Tension Wheel artifact")
  :doc "Text for the 'Tension Wheel' artifact (spiral of 12): one note per line - onset(ms) midicent dur(ms) vel tension.
The tension is assigned to the onset: all notes of a chord get the same one.
<tensions>: a number (for all chords), a list (one per chord, the last repeated),
output 3 of pole-chord-seq-revolutions (a params list - the drawn fraction, 11th element of each row, goes into the text,
so the wheel shows the letter and the hue exactly) or nil - then the tension is computed from the chords
(lowest matrix index containing the chord, n-harm 3, toler 2, range 2100..10800, a whole number):
from the chords of <ref> when <ref> is a chord-seq (assigned by onsets), otherwise from the chords of <self>;
a chord that fits no tension is skipped (message in the Listener).
Whole numbers are written as they are, fractions with 6 decimals. No ';; kolo:' header line any more -
the Tension Wheel knows only the spiral of 12.
<path>: nil - only the text on the output; t - dialog for saving a .txt file; a string - the file path.
<ref>: when the chord-seq was changed on the way (e.g. tie-chseq-notes merges notes and changes the number of chords),
connect here the source chord-seq (output 1 of pole-chord-seq-revolutions) or the list of its onsets - then the tension
is assigned by time: a chord gets the tension of the source chord with the same (or the last earlier) onset.
Without <ref>, when the number of tensions does not match the number of chords, a warning appears in the Listener.
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (let* ((box "chseq->tension-text-revolutions")
         (chords (lmidic self))
         (n (length chords))
         (ref-on (cond ((typep ref 'chord-seq) (lonset ref))
                       ((consp ref) ref)
                       (t nil)))
         (tl (cond ((numberp tensions) (make-list n :initial-element tensions))
                   ((and (consp tensions) ref-on)
                    (tension-text-by-onset (subseq (lonset self) 0 n) ref-on
                                           (mapcar #'revolutions-text-value tensions)))
                   ((consp tensions)
                    (loop for i from 0 below n
                          collect (revolutions-text-value (nth (min i (1- (length tensions))) tensions))))
                   ((typep ref 'chord-seq)
                    ;; tensions nil + :ref chord-seq: tension z akordow zrodlowych (matryca), przypisane po onsetach
                    (let ((mat (revolutions-matrix)))
                      (tension-text-by-onset (subseq (lonset self) 0 n) (lonset ref)
                                             (mapcar #'(lambda (ch) (revolutions-chord-tension ch mat)) (lmidic ref)))))
                   (t (let ((mat (revolutions-matrix)))
                        (mapcar #'(lambda (ch) (revolutions-chord-tension ch mat)) chords)))))
         (missing (count nil tl))
         (warn-len (and (consp tensions) (null ref-on) (/= (length tensions) n)))
         (txt (revolutions-text-string chords (lonset self) (ldur self) (lvel self) tl)))
    (when warn-len
      (om-print (format nil "~a: ~D tension values for ~D chords - tensions may be shifted; connect the source chord-seq to :ref"
                        box (length tensions) n)))
    ;; tension z matrycy dla akordow <self>, a kilka akordow ma ten sam onset - zwykle chord-seq po tie-chseq-notes bez :ref
    (when (and (null tensions) (not (typep ref 'chord-seq)))
      (let* ((ons (subseq (lonset self) 0 n))
             (dup (- n (length (remove-duplicates ons :test #'=)))))
        (when (> dup 0)
          (om-print (format nil "~a: ~D chord(s) with a repeated onset - tension computed from single chords; after tie-chseq-notes connect the source chord-seq to :ref"
                            box dup)))))
    (when (> missing 0)
      (om-print (format nil "~a: skipped ~D chord(s) without tension" box missing)))
    (let ((file (cond ((stringp path) path)
                      ((pathnamep path) path)
                      ((eq path t) (om-choose-new-file-dialog :directory (def-save-directory)
                                                              :types '("Text Files" "*.txt")))
                      (t nil))))
      (when file
        (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string txt o))
        (om-print (format nil "~a: saved ~A" box (namestring file)))))
    txt))

;;; --------------------------- testy ----------------------------------------
;;; Wartosci wzorcowe policzone niezaleznie w Pythonie (ulamki dokladne, erfc), 13.12.2026.

(defun alfabet-revolutions-test ()   ; ukryj
  "Spiral of 12: anchor, arrowheads, letters of whole tensions (ties), inverse, hues, floors, fundamentals,
acceptance chances (reference values from Python) and draws (statistics with a safe margin)."
  (labels ((near (a b &optional (eps 1d-9)) (< (abs (- a b)) eps))
           (rel (a b eps) (< (abs (- a b)) (* eps (abs b))))
           (tl (x) (multiple-value-list (tension->letter-revolutions x)))
           (plan (letter mode &optional (center 100) (sigma 24))
             (let ((k (spiral-letter-index letter)))
               (revolutions-plan (list (revolutions-grot k) (revolutions-pole-2 k)) '(1 0.7) mode center sigma)))
           (chance (letter mode offset tmin tmax &key (sigma 0.5) (width 1))
             (revolutions-chance (plan letter mode) (revolutions-offset-spec offset sigma width)
                                 (float tmin 1d0) (float tmax 1d0)))
           (draws (n letter mode &key (offset :gauss) (sigma 0.5) (width 1) (tmin 0) (tmax 285))
             (let ((p (plan letter mode)) (sp (revolutions-offset-spec offset sigma width)))
               (loop repeat n collect (multiple-value-list (revolutions-draw p sp (float tmin 1d0) (float tmax 1d0))))))
           (share (l pred) (/ (count-if pred l) (float (length l))))
           (notes (x) (let ((tt (revolutions-round x))) (if (< tt 37) 0 (min 12 (1+ (floor (- tt 37) 19)))))))
    (let* ((ds (draws 3000 "S" :gauss))   ; (x pole offset)
           (checks
            (list
             (list "anchor 122 7/11, I 127, U 133"
                   (and (= *revolutions-anchor* 1349/11) (= (revolutions-grot 8) 127) (= (revolutions-grot 19) 133)))
             (list "poles A, L, S"
                   (and (equal (letter-tension-poles-revolutions "A") (list (revolutions-d 1349/11) (revolutions-d 1415/11)))
                        (equal (letter-tension-poles-revolutions "L") (list (revolutions-d 1415/11) (revolutions-d 1349/11)))
                        (let ((s (letter-tension-poles-revolutions "S")))
                          (and (near (first s) 131.90909090909091d0) (near (second s) 125.9090909090909d0)))))
             (list "letters of whole tensions 122..134"
                   (equal (loop for x from 122 to 134 collect (first (tl x)))
                          '("Z" "B" "D" "E" "G" "I" "K" "M" "O" "P" "S" "U" "Z")))
             (list "offsets" (and (near (second (tl 122)) (/ -1d0 11)) (near (second (tl 123)) (/ -2d0 11))
                                  (near (second (tl 132)) (/ 1d0 11)) (near (second (tl 127)) 0d0)))
             (list "ties -> higher letter" (and (equal (subseq (tl 124) 0 2) (list "D" (/ -3d0 11)))
                                                (equal (first (tl 130)) "O") (equal (first (tl 112)) "D")
                                                (equal (first (tl 256)) "D") (equal (first (tl 280)) "D")))
             (list "0, 285, 60" (and (equal (first (tl 0)) "S") (equal (first (tl 285)) "M")
                                     (equal (first (tl 60)) "S") (near (second (tl 60)) (/ 1d0 11))))
             (list "inverse (all letters, arrowheads as double)"
                   (loop for k from 0 below 22
                         always (let ((r (tl (revolutions-d (revolutions-grot k)))))
                                  (and (equal (first r) (string (char *spiral-letters* k))) (< (abs (second r)) 1d-9)))))
             (list "letter of pole 2" (and (equal (third (tl (revolutions-d 1349/11))) "L") (equal (third (tl 132)) "G")))
             (list "hues" (and (near (fourth (tl (revolutions-d 1349/11))) (spiral-letter-hue 0) 1d-6)
                               (loop for k from 0 below 22
                                     always (near (tension-hue-revolutions (revolutions-grot k)) (spiral-letter-hue k) 1d-6))
                               (near (tension-hue-revolutions 128.63636363636363d0) (mod (+ (spiral-letter-hue 0) 180) 360) 1d-6)
                               (near (tension-hue-revolutions 140) (tension-hue-revolutions 128) 1d-6)
                               (= (length (tension-hue-revolutions '(1 2 3))) 3)))
             (list "moved into the anchor turn" (and (near (fifth (tl 60)) 132d0) (near (fifth (tl 300)) 132d0)
                                                     (near (fifth (tl 122)) 134d0) (near (fifth (tl 0)) 132d0)
                                                     (near (fifth (tl 285)) 129d0)))
             (list "list of tensions" (equal (tension->letter-revolutions '(127 133 132)) '("I" "U" "S")))
             (list "floors" (and (= (length (revolutions-floors 1349/11)) 24) (= (first (revolutions-floors 1349/11)) 29/11)
                                 (loop for k from 0 below 22
                                       always (= (length (revolutions-floors (revolutions-grot k))) (if (<= 12 k 17) 23 24)))
                                 (let ((f5 (nth-value 4 (letter-tension-poles-revolutions "S"))))
                                   (and (= (length (first f5)) 23) (near (first (first f5)) 11.909090909090908d0)
                                        (= (length (second f5)) 24) (near (first (second f5)) 5.909090909090909d0)
                                        (near (car (last (second f5))) 281.90909090909093d0)))))
             (list "fundamentals" (equal (loop for k from 0 below 22 collect (revolutions-fundamental (revolutions-grot k)))
                                         '("A" "A" "Ab" "Ab" "G" "G" "F#" "F#" "F" "E" "E" "Eb" "Eb" "D" "D" "C#" "C#" "C" "C" "B" "Bb" "Bb")))
             (list "matrix notes of the poles" (equal (nth-value 3 (letter-tension-poles-revolutions "A"))
                                                      (list (nth 123 (revolutions-matrix)) (nth 129 (revolutions-matrix)))))
             (list "list of letters" (equal (letter-tension-poles-revolutions '("A" "L"))
                                            (list (list (revolutions-d 1349/11) (revolutions-d 1415/11))
                                                  (list (revolutions-d 1415/11) (revolutions-d 1349/11)))))
             (list "chance S, floors gauss 100/24, 0..285" (> (chance "S" :gauss :gauss 0 285) 0.999999d0))
             (list "chance S, floors uniform, 100..200" (rel (chance "S" :uniform :gauss 100 200) 0.359013943916998d0 1d-5))
             (list "chance S, floors uniform, 125..126" (rel (chance "S" :uniform :gauss 125 126) 0.009223857422547322d0 1d-5))
             (list "chance S, floors uniform, 128.8..129" (rel (chance "S" :uniform :gauss 128.8d0 129d0) 1.276006719237137d-10 1d-3))
             (list "chance S, floors gauss, 100..200" (rel (chance "S" :gauss :gauss 100 200) 0.5093080372528456d0 1d-5))
             (list "chance A, offset uniform, 50..60" (rel (chance "A" :gauss :uniform 50 60) 0.027634370862316356d0 1d-5))
             (list "chance G, floors gauss, 0..40" (rel (chance "G" :gauss :gauss 0 40) 0.0050014901966376375d0 1d-5))
             (list "below the threshold" (and (< (chance "S" :uniform :gauss 128.8d0 129d0) *revolutions-min-chance*)
                                              (equal (revolutions-low-chances '(0.5d0 1d-9 0.3d0 0d0)) '(2 4))
                                              (null (revolutions-low-chances '(1d0 1d-5)))))
             (list "chance text" (and (search "36%" (revolutions-chance-string 0.359d0))
                                      (search "1.28e-10" (revolutions-chance-string 1.28d-10))))
             (list "draws in 0..285" (every #'(lambda (d) (and (<= 0 (first d) 285) (member (second d) '(1 2)))) ds))
             (list "pole weights 1 : 0.7 (expected 0.588)" (< 0.55 (share ds #'(lambda (d) (= (second d) 1))) 0.63))
             (list "sigma 0.5: the letter of the pole (expected 0.415)"
                   (< 0.37 (share ds #'(lambda (d) (equal (first (tl (first d))) (if (= (second d) 1) "S" "G")))) 0.46))
             (list "floors gauss 100/24: 3..5 notes in C3-B3 (expected 0.74)"
                   (< 0.70 (share ds #'(lambda (d) (<= 3 (notes (first d)) 5))) 0.78))
             (list "range 100..200" (every #'(lambda (d) (<= 100 (first d) 200)) (draws 500 "S" :uniform :tmin 100 :tmax 200)))
             (list "offset uniform within width"
                   (let ((offs (mapcar #'third (draws 1000 "A" :gauss :offset :uniform :width 1))))
                     (and (every #'(lambda (o) (<= -1 o 1)) offs) (some #'(lambda (o) (> (abs o) 0.9)) offs))))
             (list "offset curve: triangle and ramp"
                   (let* ((tri (mapcar #'third (draws 2000 "A" :gauss :offset '((0 1 2) (0 1 0)) :width 1)))
                          (ramp (mapcar #'third (draws 2000 "A" :gauss :offset '((0 1) (0 1)) :width 1)))
                          (spec (revolutions-offset-spec '((0 1 2) (0 1 0)) 0.5 1)))
                     (and (every #'(lambda (o) (<= -1 o 1)) tri)
                          (< 0.28 (/ (reduce #'+ (mapcar #'abs tri)) 2000) 0.39)
                          (< 0.25 (/ (reduce #'+ ramp) 2000) 0.42)
                          (near (revolutions-offset-mass spec -1 0) 0.5d0)
                          (near (revolutions-offset-mass spec 0 0.5d0) 0.375d0))))
             (list "floors curve" (let ((p (plan "S" '((0 100 101 285) (0 0 1 1))))
                                        (sp (revolutions-offset-spec :gauss 0.5 1)))
                                    (and (loop for row in p
                                               always (loop for f in (third row) for w in (fourth row) always (or (zerop w) (> f 100))))
                                         (loop repeat 300
                                               always (multiple-value-bind (x pole off) (revolutions-draw p sp 0d0 285d0)
                                                        (declare (ignore pole))
                                                        (> (- x off) 100))))))
             (list "floors uniform: equal weights" (every #'(lambda (w) (near w (/ 1d0 23))) (fourth (first (plan "S" :uniform)))))
             (list "tension-sigma 0: exactly on the poles" (every #'(lambda (d) (zerop (third d))) (draws 200 "S" :gauss :sigma 0)))
             (list "pick-pole-tension-revolutions"
                   (let ((r (multiple-value-list (pick-pole-tension-revolutions '(131.90909090909091d0 125.9090909090909d0)))))
                     (and (= (length r) 4) (integerp (first r)) (= (first r) (revolutions-round (fourth r)))
                          (member (second r) '(1 2)))))
             (list "pole-chord-revolutions"
                   (let ((r (multiple-value-list (pole-chord-revolutions "S" 4 :tmin 100 :tmax 140))))
                     (and (= (length r) 5) (<= 100 (fifth r) 140) (= (second r) (revolutions-round (fifth r)))
                          (subsetp (first r) (nth (second r) (revolutions-matrix)) :test #'=))))
             (list "pole-chord-seq-revolutions rows"
                   (let ((rows (nth-value 2 (pole-chord-seq-revolutions "S" 6 :floor-center '(60 80 100 120 140 160) :floor-sigma 12))))
                     (and (= (length rows) 6)
                          (every #'(lambda (r) (and (= (length r) 11) (integerp (nth 7 r)) (= (nth 7 r) (revolutions-round (nth 10 r)))
                                                    (member (nth 8 r) '(1 2)) (< (abs (nth 9 r)) 5)))
                                 rows))))
             (list "svg" (let ((x (revolutions-svg-string 600 t "Helvetica" nil "t" t)))
                           (and (search "<svg" x) (search "</svg>" x) (= (count #\< x) (count #\> x))
                                (search ">123</text>" x) (search ">134</text>" x) (search ">S</text>" x)
                                (search ">122,64</text>" x))))))
           (bad (loop for c in checks unless (second c) collect (first c))))
      (om-print (if bad
                    (format nil "alfabet-revolutions-test: ERROR in: ~{~a~^, ~}" bad)
                    "alfabet-revolutions-test: OK"))
      (null bad))))

(defun chseq->tension-text-revolutions-test ()   ; ukryj
  "Format of the text, the drawn fraction from the params of pole-chord-seq-revolutions, whole tensions from
the chords (with :ref by onsets), no ';; kolo:' header line."
  (let* ((cs (make-instance 'chord-seq :lmidic '((6000 6700) (6200)) :lonset '(0 1000)
                                       :ldur '((1500 1000) (750)) :lvel '((100 90) (80))))
         (t1 (chseq->tension-text-revolutions cs '(150 187)))
         (t2 (chseq->tension-text-revolutions cs '((5000 1200 3 2 nil (6000 6700) (1 0.7) 123 1 0.0909d0 122.63636363636364d0)
                                                   (5000 1200 3 1 nil (6200 6200) (1 0.7) 203 2 -0.2d0 203.25d0))))
         (t3 (chseq->tension-text-revolutions cs 120))
         (src (make-instance 'chord-seq :lmidic '((6000) (6200) (6400)) :lonset '(0 500 1000)
                                        :ldur '((400) (400) (400)) :lvel '((100) (100) (100))))
         (t4 (chseq->tension-text-revolutions cs '(150 160 170) :ref src))
         (split (make-instance 'chord-seq :lmidic '((6000) (6700) (6200)) :lonset '(0 0 1000)
                                          :ldur '((1500) (1000) (750)) :lvel '((100) (90) (80))))
         (t5 (chseq->tension-text-revolutions split nil :ref cs))
         (mat (revolutions-matrix))
         (checks (list (list "lines" (search (format nil "0  6000  1500  100  150~%0  6700  1000  90  150~%1000  6200  750  80  187") t1))
                       (list "fraction from the params" (and (search "0  6000  1500  100  122.636364" t2)
                                                             (search "1000  6200  750  80  203.250000" t2)))
                       (list "single tension" (search "1000  6200  750  80  120" t3))
                       (list "header, no kolo line" (and (eql 0 (search ";; tension-text" t1)) (null (search ";; kolo" t1))))
                       (list "ref by onsets" (and (search "0  6700  1000  90  150" t4) (search "1000  6200  750  80  170" t4)))
                       (list "nil + ref: whole tension from the source chords"
                             (and (= (revolutions-chord-tension '(6000 6700) mat) 60) (= (revolutions-chord-tension '(6200) mat) 46)
                                  (search "0  6000  1500  100  60" t5) (search "0  6700  1000  90  60" t5)
                                  (search "1000  6200  750  80  46" t5)))))
         (bad (loop for c in checks unless (second c) collect (first c))))
    (om-print (if bad
                  (format nil "chseq->tension-text-revolutions-test: ERROR in: ~{~a~^, ~}" bad)
                  "chseq->tension-text-revolutions-test: OK"))
    (null bad)))

(defun alfabet-revolutions-pattern-test ()   ; ukryj
  "<pattern> in the -revolutions boxes: nearest tension of the pattern (ties -> lower), anchor = drawn pole on its floor
rounded, no pattern tension in tmin..tmax -> tension kept, draws of the three boxes (every tension in the pattern,
the drawn fraction unchanged), random pattern (sum 7 or 19)."
  (let* ((pat '(2 1 4))
         (a 1349/11)
         (pt #'(lambda (tt x off &optional (lo 0d0) (hi 285d0)) (revolutions-pattern-tension tt x off pat lo hi)))
         (in-pattern #'(lambda (tt x off lo hi)
                         (member tt (tension-pattern-set (revolutions-round (- x off)) pat (ceiling lo) (floor hi)))))
         (seq (multiple-value-list (pole-chord-seq-revolutions "A" 300 :width 3 :offset :uniform :pattern pat :tmin 60 :tmax 200)))
         (rows (third seq))
         (picks (loop repeat 300 collect (multiple-value-list
                                          (pick-pole-tension-revolutions (letter-tension-poles-revolutions "S")
                                                                         :pattern '(12) :width 3 :offset :uniform))))
         (chords (loop repeat 100 collect (multiple-value-list (pole-chord-revolutions "G" 3 :pattern pat :tension-sigma 1.5))))
         (rnd (resolve-tension-pattern '(:random 1)))
         (checks
          (list
           (list "pattern set of A (2 1 4)"
                 (equal (tension-pattern-set 123 pat 116 133) '(116 118 119 123 125 126 130 132 133)))
           (list "nearest, ties -> lower"
                 (equal (mapcar #'(lambda (tt) (funcall pt tt (float a 1d0) 0d0)) '(122 123 124 127 128 129))
                        '(123 123 123 126 126 130)))
           (list "anchor on a lower floor (110.84 -> 111)"
                 (equal (mapcar #'(lambda (tt) (funcall pt tt (+ (float (- a 12) 1d0) 0.2d0) 0.2d0)) '(112 116 117))
                        '(111 114 118)))
           (list "no pattern -> unchanged" (= (revolutions-pattern-tension 124 122.6d0 0d0 nil 0d0 285d0) 124))
           (list "nothing of the pattern in tmin..tmax -> nearest of the pattern outside"
                 (and (= (revolutions-pattern-tension 125 (float a 1d0) 0d0 '(7) 124d0 128d0) 123)
                      (= (revolutions-pattern-tension 127 (float a 1d0) 0d0 '(7) 124d0 128d0) 130)))
           (list "pole-chord-seq-revolutions: tensions in the pattern, fraction kept"
                 (every #'(lambda (r) (let ((tt (nth 7 r)) (off (nth 9 r)) (x (nth 10 r)))
                                        (and (funcall in-pattern tt x off 60d0 200d0) (<= 60 x 200) (<= 60 tt 200))))
                        rows))
           (list "pole-chord-seq-revolutions: pattern changes some tensions"
                 (some #'(lambda (r) (/= (nth 7 r) (revolutions-round (nth 10 r)))) rows))
           (list "pick-pole-tension-revolutions (12): tension = drawn pole on its floor, rounded"
                 (every #'(lambda (p) (destructuring-bind (tt pole off x) p
                                        (declare (ignore pole))
                                        (= tt (revolutions-round (- x off)))))
                        picks))
           (list "pole-chord-revolutions: tensions in the pattern"
                 (every #'(lambda (c) (destructuring-bind (ch tt pole off x) c
                                        (declare (ignore ch pole))
                                        (funcall in-pattern tt x off 0d0 285d0)))
                        chords))
           (list "pattern-shift: (2 1 4) from 123 + 1"
                 (and (equal (tension-pattern-set (+ 123 1) pat 117 134) '(117 119 120 124 126 127 131 133 134))
                      (equal (mapcar #'(lambda (tt) (revolutions-pattern-tension tt (float a 1d0) 0d0 pat 0d0 285d0 1)) '(123 125 128 130))
                             '(124 124 127 131))
                      (= (revolutions-pattern-tension 126 (float a 1d0) 0d0 pat 0d0 285d0 -1) 125)
                      (= (revolutions-pattern-tension 123 122.4d0 0d0 pat 0d0 285d0 0.4d0) 123)   ; round(122.8) = 123, not 122 + 0
                      (= (revolutions-pattern-tension 122 (float a 1d0) 0d0 pat 0d0 285d0 -0.2d0) 122)
                      (= (revolutions-pattern-tension 122 (float a 1d0) 0d0 pat 0d0 285d0 -0.1d0) 123)))
           (list "pole-chord-seq-revolutions with a list of pattern-shift"
                 (let ((rs (third (multiple-value-list
                                   (pole-chord-seq-revolutions "A" 40 :width 3 :offset :uniform :pattern '(7)
                                                               :pattern-shift '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 3))))))
                   (loop for r in rs for i from 0
                         always (= (mod (- (nth 7 r) (revolutions-round (+ (- (nth 10 r) (nth 9 r)) (if (< i 20) 0 3)))) 7) 0))))
           (list "time pairs: segments"
                 (let ((sg (revolutions-time-segments '((8000 (7)) (0 (2 1 4)) (16000 nil)))))
                   (and (equal (revolutions-time-value sg 0) '(2 1 4)) (equal (revolutions-time-value sg 7999) '(2 1 4))
                        (equal (revolutions-time-value sg 8000) '(7)) (null (revolutions-time-value sg 20000))
                        (equal (revolutions-time-value (revolutions-time-segments '((1000 (7)))) 0) '(7))
                        (not (revolutions-time-list-p '(2 1 4))) (not (revolutions-time-list-p '(:random 1))))))
           (list "dur in time: onsets and durations"
                 (multiple-value-bind (ons ds) (revolutions-onsets-durs '((0 1000) (3000 500) (4000 250)) 8 "test")
                   (and (equal ons '(0 1000 2000 3000 3500 4000 4250 4500))
                        (equal ds '(1000 1000 1000 500 500 250 250 250))
                        (equal (multiple-value-list (revolutions-onsets-durs 600 3 "test")) '((0 600 1200) (600 600 600))))))
           (list "pole-chord-seq-revolutions: dur in time"
                 (let ((sq (first (multiple-value-list (pole-chord-seq-revolutions "A" 8 :dur '((0 1000) (3000 500)))))))
                   (and (equal (subseq (lonset sq) 0 8) '(0 1000 2000 3000 3500 4000 4500 5000))   ; OM adds the end onset
                        (equal (mapcar #'first (ldur sq)) '(1000 1000 1000 500 500 500 500 500)))))
           (list "pole-chord-seq-revolutions: pattern in time"
                 (let* ((r (multiple-value-list
                            (pole-chord-seq-revolutions "A" 12 :width 3 :offset :uniform :dur 500
                                                        :pattern '((0 (7)) (3000 nil) (4000 :random)))))
                        (rows (third r)))
                   (and (loop for rw in (subseq rows 0 6)   ; onsets 0..2500: pattern (7)
                              always (zerop (mod (- (nth 7 rw) (revolutions-round (- (nth 10 rw) (nth 9 rw)))) 7)))
                        (loop for rw in (subseq rows 6 8)   ; 3000, 3500: no pattern
                              always (= (nth 7 rw) (revolutions-round (nth 10 rw)))))))
           (list "random pattern: sum 7 or 19" (member (reduce #'+ rnd) '(7 19)))))
         (bad (loop for (name ok) in checks unless ok collect name)))
    (om-print (if bad (format nil "ERROR in: ~{~a~^, ~}" bad) "OK") "alfabet-revolutions-pattern-test:")
    (null bad)))

;;; --------------------------- liczba akordow dla :dur w czasie --------------

(defmethod! n-chords-revolutions ((times list) (durs list))
  :icon 9123
  :initvals '((0 8000 16000 24000) (1000 500 250))
  :indoc '("time caesuras (ms): where the <dur> values start, the total length of the run last"
           "<dur> values (ms), one per caesura")
  :outdoc '("number of chords")
  :doc "Number of chords (n-chords) for pole-chord-seq-revolutions with <dur> changing in time.
<times> - the caesuras in ms where the <dur> values start, with the total length of the run as the last value;
<durs> - the <dur> values, one per caesura. E.g. (0 8000 16000 24000) and (1000 500 250): from 0 ms chords every
1000 ms, from 8000 every 500, from 16000 every 250, up to 24000 ms - 8 + 16 + 32 = 56 chords.
Without the 0 at the start ((8000 16000 24000) with three values) the first value counts from 0.
Chords are counted as pole-chord-seq-revolutions places them (a new value counts from the first chord whose onset
reaches its caesura; durations rounded to whole ms); a chord counts when its onset lies before the total length.
The caesuras without the total length and the values make the pairs for <dur>: ((0 1000) (8000 500) (16000 250)).
Alfabet Revolutions (spiral of 12) - do not mix with boxes of the spiral of 132."
  (let* ((box "n-chords-revolutions")
         (ts (copy-list times))
         (ds (copy-list durs)))
    (unless (and ts ds (every #'realp ts) (every #'realp ds))
      (om-message-abort (format nil "~a: <times> and <durs> must be lists of numbers" box)))
    (cond ((= (length ts) (1+ (length ds))))
          ((and (= (length ts) (length ds)) (> (first ts) 0)) (push 0 ts))
          (t (om-message-abort
              (format nil "~a: ~D caesuras and ~D values - give one more caesura than values (the total length last)"
                      box (length ts) (length ds)))))
    (unless (apply #'< ts)
      (om-message-abort (format nil "~a: the caesuras ~a must grow" box ts)))
    (let ((segs (mapcar #'list (butlast ts) ds))
          (total (car (last ts)))
          (tm 0) (n 0))
      (loop while (< tm total)
            do (let ((d (round (revolutions-time-value segs tm))))
                 (when (< d 1)
                   (om-message-abort (format nil "~a: <dur> ~a at ~a ms - durations must be at least 1 ms" box d tm)))
                 (incf n) (incf tm d)))
      n)))

(defun n-chords-revolutions-test ()   ; ukryj
  "n-chords-revolutions: known counts, caesuras without 0, uneven durations, agreement with the onsets of
pole-chord-seq-revolutions (revolutions-onsets-durs)."
  (let* ((checks
          (list
           (list "0 8000 16000 24000 / 1000 500 250 -> 56"
                 (= (n-chords-revolutions '(0 8000 16000 24000) '(1000 500 250)) 56))
           (list "without 0 -> 56" (= (n-chords-revolutions '(8000 16000 24000) '(1000 500 250)) 56))
           (list "0 1000 / 300 -> 4 (0 300 600 900)" (= (n-chords-revolutions '(0 1000) '(300)) 4))
           (list "0 3000 5000 / 1000 1500 -> 5 (0 1000 2000 3000 4500)"
                 (= (n-chords-revolutions '(0 3000 5000) '(1000 1500)) 5))
           (list "agreement with pole-chord-seq-revolutions onsets"
                 (let* ((n (n-chords-revolutions '(0 3000 7000 9000) '(700 450 1000)))
                        (ons (revolutions-onsets-durs '((0 700) (3000 450) (7000 1000)) (1+ n) "test")))
                   (and (< (nth (1- n) ons) 9000) (>= (nth n ons) 9000))))))
         (bad (loop for (name ok) in checks unless ok collect name)))
    (om-print (if bad (format nil "ERROR in: ~{~a~^, ~}" bad) "OK") "n-chords-revolutions-test:")
    (null bad)))
