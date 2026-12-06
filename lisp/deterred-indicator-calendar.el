;;; deterred-indicator-calendar.el --- Indicator calendar display -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Render cached daily measurements in week columns.  Each calendar block
;; is a single SVG on graphical displays or a grid of text cells on terminals.

;;; Code:

(require 'calendar)
(require 'cl-lib)
(require 'color)
(require 'deterred-timeline)
(require 'image)
(require 'seq)
(require 'subr-x)

(declare-function svg-create "svg")
(declare-function svg-text "svg")
(declare-function svg-rectangle "svg")
(declare-function svg-image "svg")

(defcustom deterred-indicator-calendar-use-svg t
  "Display daily calendars as SVG images when the frame supports them.
With nil, display individually navigable text cells on every frame."
  :type 'boolean :group 'deterred)

(defconst deterred-indicator-calendar--color-ramps
  '((("#a6d68d" "#399545" "#196034" "#082a19") ; Green
     ("#18512a" "#288541" "#3dc361" "#cbfddc"))
    (("#e4beaf" "#ce6034" "#803925" "#2e110c") ; Rust
     ("#7b2d21" "#be5537" "#e09b80" "#f9f0ec"))
    (("#a2cce7" "#3287be" "#215275" "#0a1b2a") ; Blue
     ("#1a4974" "#317aad" "#75b2db" "#e9f3f9"))
    (("#f0bc92" "#c5671b" "#75411b" "#291407") ; Orange
     ("#703713" "#ae6128" "#e99959" "#fcefe6"))
    (("#d3bee8" "#9d6ac8" "#673693" "#211332") ; Violet
     ("#583288" "#925cc3" "#c09fdb" "#f5eff9"))
    (("#dec478" "#957f2c" "#5d4d19" "#1f1907") ; Gold
     ("#544514" "#8a7226" "#c7a93e" "#f7f1df"))
    (("#8ad4c9" "#358e82" "#205752" "#091d1b") ; Teal
     ("#184e4a" "#30817a" "#4cbdae" "#e4f5f2"))
    (("#eab9c9" "#c95c82" "#843151" "#2c101b") ; Pink
     ("#772c48" "#be4e79" "#dd98b0" "#faeff2"))
    (("#ebc064" "#ab7619" "#674915" "#231806") ; Amber
     ("#5f4111" "#9a6c1f" "#e09f2d" "#faf1db"))
    (("#c0c4e8" "#6e7bc9" "#374896" "#121832") ; Indigo
     ("#324187" "#5d6fc3" "#a0a9dc" "#f0f1f9"))
    (("#eeb7cb" "#cd5887" "#833157" "#2c101f") ; Rose
     ("#762b52" "#bd4d81" "#e096b4" "#fbeef3"))
    (("#9dcedb" "#3a8b9d" "#23555e" "#0c1c20") ; Cyan
     ("#204c56" "#347f8c" "#6ab7c8" "#e8f3f6")))
  "Built-in color ramps on light and dark backgrounds, in increasing magnitude.
Each successive pair of ramps supplies one indicator's positive and negative
colors.  Adjacent shades are spaced about 2:1 in luminance contrast.")

(defcustom deterred-indicator-calendar-positive-colors
  (car (nth 0 deterred-indicator-calendar--color-ramps))
  "Four colors for increasing positive daily indicator values.
Built-in ramps adapt to the frame background."
  :type '(list color color color color) :group 'deterred)

(defface deterred-indicator-calendar-zero
  '((((class color) (background light)) :foreground "#d8dee4")
    (((class color) (background dark)) :foreground "#343c46")
    (t :inherit shadow))
  "Face of a measured zero in an indicator calendar."
  :group 'deterred)

(defcustom deterred-indicator-calendar-negative-colors
  (car (nth 1 deterred-indicator-calendar--color-ramps))
  "Four colors for increasing negative magnitudes in daily calendars.
Built-in ramps adapt to the frame background."
  :type '(list color color color color) :group 'deterred)

(defcustom deterred-indicator-calendar-additional-palettes
  (cl-loop for (positive negative) on (cddr deterred-indicator-calendar--color-ramps) by #'cddr
           collect (list (car positive) (car negative)))
  "Palettes for additional indicators in the daily view, in display order.
Each entry has four positive colors and four negative colors, ordered by
increasing magnitude.  The first indicator uses
`deterred-indicator-calendar-positive-colors' and
`deterred-indicator-calendar-negative-colors'.  Further indicators use
new hues derived from the first palette."
  :type '(repeat (list (list :tag "Positive" color color color color)
                       (list :tag "Negative" color color color color)))
  :group 'deterred)

(defun deterred-indicator-calendar--rotate-color (color turns)
  "Rotate the hue of COLOR by TURNS, preserving its saturation and luminance."
  (let* ((rgb (mapcar (lambda (c) (/ c 65535.0)) (deterred-indicator-calendar--rgb color)))
         (hsl (apply #'color-rgb-to-hsl rgb))
         (hue (mod (+ (car hsl) turns) 1.0))
         (luminance (cadr (apply #'color-srgb-to-xyz rgb)))
         (low 0.0) (high 1.0))
    ;; Holding HSL lightness fixed would make some hues much brighter than others.
    (dotimes (_ 12)
      (let ((lightness (/ (+ low high) 2)))
        (setq rgb (color-hsl-to-rgb hue (cadr hsl) lightness))
        (if (< (cadr (apply #'color-srgb-to-xyz rgb)) luminance)
            (setq low lightness)
          (setq high lightness))))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (round (* c 255))) rgb))))

(defun deterred-indicator-calendar--palette (index)
  "Return the positive and negative colors for INDEX on the current frame."
  (let* ((extra (length deterred-indicator-calendar-additional-palettes))
         (ramps (if (<= 1 index extra)
                    (nth (1- index) deterred-indicator-calendar-additional-palettes)
                  (list deterred-indicator-calendar-positive-colors
                        deterred-indicator-calendar-negative-colors))))
    (when (eq (frame-parameter nil 'background-mode) 'dark)
      (setq ramps (mapcar (lambda (ramp)
                            (or (cadr (assoc ramp deterred-indicator-calendar--color-ramps)) ramp))
                          ramps)))
    (if (<= index extra)
        ramps
      ;; Golden-ratio spacing distributes further hues around the color wheel.
      (let ((turns (* (- index extra) 0.61803398875)))
        (mapcar (lambda (ramp)
                  (mapcar (lambda (color) (deterred-indicator-calendar--rotate-color color turns))
                          ramp))
                ramps)))))

(defun deterred-indicator-calendar-describe ()
  "Show the exact date, value and unit of the calendar cell at point."
  (interactive)
  (when-let ((description (get-text-property (point) 'help-echo)))
    (message "%s" description)))

(defvar deterred-indicator-calendar--cell-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'deterred-indicator-calendar-describe)
    map))

(defun deterred-indicator-calendar--scales (rows)
  "Return per-unit (NEGATIVE-MAGNITUDE . POSITIVE-MAGNITUDE) bounds for ROWS."
  (let ((scales (make-hash-table :test #'equal)))
    (dolist (row rows)
      (unless (plist-get row :error)
        (let* ((unit (plist-get row :unit))
               (bounds (or (gethash unit scales) (puthash unit (cons 0 0) scales))))
          (seq-doseq (value (plist-get row :values))
            (when value
              (setcar bounds (max (car bounds) (- value)))
              (setcdr bounds (max (cdr bounds) value)))))))
    scales))

(defun deterred-indicator-calendar--cell-width ()
  "Return the display width reserved for one timeline square."
  (max 1 (string-width deterred-timeline-symbol)))

(defun deterred-indicator-calendar--rgb (color)
  "Return the 16-bit RGB components of COLOR, preserving literal hex colors."
  (when (stringp color)
    (or (color-values-from-color-spec color)
        (tty-color-standard-values (downcase color))
        (color-values color))))

(defun deterred-indicator-calendar--faint-color (color)
  "Mix one part COLOR into four parts of the current background."
  (let ((background (or (deterred-indicator-calendar--rgb (face-background 'default nil t))
                        (if (eq (frame-parameter nil 'background-mode) 'dark)
                            '(0 0 0) '(65535 65535 65535)))))
    (apply #'format "#%02x%02x%02x"
           (cl-mapcar (lambda (bg fg) (round (+ (* 4 bg) fg) (* 5 257)))
                      background (or (deterred-indicator-calendar--rgb color)
                                     (user-error "Unknown calendar color %S" color))))))

(defun deterred-indicator-calendar--fixed-bands (thresholds)
  "Pair THRESHOLDS with their positive and negative colors.
Include a faint band below the first cutoff.  Return nil for automatic scaling."
  (when thresholds
    (cl-mapcar #'list (cons 0 thresholds)
               (cons (deterred-indicator-calendar--faint-color
                      (nth 1 deterred-indicator-calendar-positive-colors))
                     deterred-indicator-calendar-positive-colors)
               (cons (deterred-indicator-calendar--faint-color
                      (nth 1 deterred-indicator-calendar-negative-colors))
                     deterred-indicator-calendar-negative-colors))))

(defun deterred-indicator-calendar--value-face (value bounds &optional bands)
  "Return the face for VALUE using fixed BANDS or the observed BOUNDS."
  (cond
   ((null value) 'shadow)
   ((zerop value) 'deterred-indicator-calendar-zero)
   (bands
    (let ((band (cl-find-if (lambda (band) (>= (abs value) (car band))) bands :from-end t)))
      (list :foreground (nth (if (< value 0) 2 1) band))))
   (t
    (let* ((negative (< value 0))
           (limit (if negative (car bounds) (cdr bounds)))
           (level (min 3 (max 0 (1- (ceiling (* 4 (/ (float (abs value)) limit)))))))
           (colors (if negative deterred-indicator-calendar-negative-colors
                     deterred-indicator-calendar-positive-colors)))
      (list :foreground (nth level colors))))))

(defun deterred-indicator-calendar--mark (value bounds &optional bands)
  "Color the timeline square for VALUE using BANDS or shared BOUNDS."
  (propertize (if (null value) (string-pad "?" (deterred-indicator-calendar--cell-width))
                deterred-timeline-symbol)
              'face (deterred-indicator-calendar--value-face value bounds bands)))

(defun deterred-indicator-calendar--description (date value unit)
  "Format a measurement of VALUE in UNIT on DATE."
  (concat date "  " (if value (number-to-string value) "unknown")
          (if (and value unit) (concat " " unit) "")))

(defun deterred-indicator-calendar--cell (value bounds description &optional bands)
  "Return the mark for VALUE with its mouse and keyboard DESCRIPTION."
  (propertize (deterred-indicator-calendar--mark value bounds bands)
              'help-echo description 'keymap deterred-indicator-calendar--cell-map
              'mouse-face 'highlight 'rear-nonsticky t))

(defun deterred-indicator-calendar--fixed-legend (bands side)
  "Insert the swatches for one signed SIDE of fixed BANDS."
  (let ((negative (< side 0))
        (first-limit (car (nth 1 bands))))
    (dolist (band (if negative (reverse bands) bands))
      (let* ((lower (car band))
             (faint (zerop lower))
             (comparison (if negative (if faint ">" "≤") (if faint "<" "≥")))
             (edge (* side (if faint first-limit lower))))
        (insert (propertize deterred-timeline-symbol
                            'face (list :foreground (nth (if negative 2 1) band)))
                (format " %s%s  " comparison (number-to-string edge)))))))

(defun deterred-indicator-calendar--legend (bounds unit &optional bands)
  "Insert the legend for UNIT using fixed BANDS or observed BOUNDS."
  (insert "Scale ")
  (dolist (side '(-1 1))
    (when (= side 1) (insert (deterred-indicator-calendar--mark 0 bounds) " 0  "))
    (let ((limit (if (< side 0) (car bounds) (cdr bounds))))
      (when (> limit 0)
        (if bands
            (deterred-indicator-calendar--fixed-legend bands side)
          (dolist (n (if (< side 0) '(4 3 2 1) '(1 2 3 4)))
            (let ((value (* side limit (/ n 4.0))))
              (insert (deterred-indicator-calendar--mark value bounds)
                      (format " %s%.4g  " (if (< side 0) "≥" "≤") value))))))))
  (insert (propertize (if (deterred-indicator-calendar--graphical-p (or (get-buffer-window) (selected-window)))
                          "□" "?")
                      'face 'shadow)
          " unknown" (if unit (format "  (%s)" unit) "") "\n"))

(defun deterred-indicator-calendar--months (dates start end offset weeks cell-width)
  "Make the month header for the DATES block [START, END).
OFFSET is the first date's Monday-based weekday.  Each of the WEEKS
occupies CELL-WIDTH display columns."
  (let ((header "") last-month)
    (dotimes (week weeks)
      (let* ((last (min (1- end) (- (+ start (* 7 (1+ week))) offset 1)))
             (month (substring (aref dates last) 5 7))
             (position (* cell-width week))
             (gap (- position (string-width header))))
        (when (and (not (equal month last-month)) (or (string-empty-p header) (> gap 0)))
          (setq header (concat header (make-string gap ?\s)
                               (calendar-month-name (string-to-number month) t))
                last-month month))))
    header))

(defun deterred-indicator-calendar--text-grid (dates start end offset row bounds bands)
  "Insert the text grid for ROW on DATES from START to END using BANDS or BOUNDS.
OFFSET is the weekday of DATES[START], with Monday numbered zero."
  (let* ((values (plist-get row :values))
         (unit (plist-get row :unit))
         (weeks (ceiling (+ offset (- end start)) 7))
         (cell-width (deterred-indicator-calendar--cell-width))
         (blank (make-string cell-width ?\s)))
    (insert "    " (deterred-indicator-calendar--months dates start end offset weeks cell-width) "\n")
    (dotimes (weekday 7)
      (insert (aref ["Mon " "Tue " "Wed " "Thu " "Fri " "Sat " "Sun "] weekday))
      (dotimes (week weeks)
        (let ((i (- (+ start (* 7 week) weekday) offset)))
          (if (or (< i start) (>= i end))
              (insert blank)
            (let* ((value (aref values i))
                   (description (deterred-indicator-calendar--description (aref dates i) value unit)))
              (insert (deterred-indicator-calendar--cell value bounds description bands))))))
      (insert "\n"))))

(defun deterred-indicator-calendar-svg--color (face fallback)
  "Return an SVG foreground color for FACE, or FALLBACK if unspecified.
FACE is a face symbol or a plist with a :foreground attribute.  Convert
Emacs color names such as gray50 to portable SVG hex colors."
  (let ((color (if (symbolp face) (face-foreground face nil t) (plist-get face :foreground))))
    (cond
     ((and (stringp color) (string-match-p "\\`#[[:xdigit:]]\\{6\\}\\'" color)) color)
     (t (if-let ((rgb (deterred-indicator-calendar--rgb color)))
            (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (/ c 257)) rgb))
          fallback)))))

(defun deterred-indicator-calendar-svg--months (svg dates start end offset weeks left pitch width font color)
  "Draw month labels for the block of DATES between START and END in SVG.
OFFSET, WEEKS, LEFT and PITCH describe its week columns.  Keep labels of
size FONT and COLOR within WIDTH and clear of the preceding month."
  (let (shown (next-x left))
    (dotimes (week weeks)
      (let* ((index (if (zerop week) start
                      (min (1- end) (+ start (* (1+ week) 7) (- offset) -1))))
             (month (substring (aref dates index) 5 7))
             (label (calendar-month-name (string-to-number month) t))
             (label-width (ceiling (* 0.7 font (string-width label))))
             (x (min (+ left (* pitch week)) (- width label-width))))
        (when (and (not (equal month shown)) (>= x next-x))
          (svg-text svg label :x x :y font :font-size font :fill color)
          (setq shown month next-x (+ x label-width 2)))))))

(defun deterred-indicator-calendar-svg-image (dates start end offset row bounds available-width &optional bands)
  "Return a transparent SVG for ROW on DATES from START through END exclusive.
OFFSET is the Monday-based weekday of the first displayed date.  BOUNDS
holds the shared negative and positive scale magnitudes.  BANDS overrides
the automatic scale.  AVAILABLE-WIDTH is the text area in pixels.  Each
square has a `deterred-indicator-calendar-day' hotspot with its date and value."
  (require 'svg)
  (let* ((weeks (ceiling (+ offset (- end start)) 7))
         (font (max 10 (min 14 (round (* 0.7 (frame-char-height))))))
         (left (+ (* 2 font) 6))
         (gap 2)
         (pitch (max 5 (min (+ font gap) (/ (+ (- available-width left) gap) weeks))))
         (side (- pitch gap))
         (top (+ font 5))
         (width (+ left (max (ceiling (* 2.1 font)) (- (* weeks pitch) gap))))
         (height (+ top (- (* 7 pitch) gap)))
         (svg (svg-create width height :font-family "sans-serif"))
         (labels (deterred-indicator-calendar-svg--color
                  'shadow (if (eq (frame-parameter nil 'background-mode) 'dark) "#9da7b0" "#57606a")))
         (values (plist-get row :values))
         (unit (plist-get row :unit))
         (colors (make-hash-table :test #'equal))
         hotspots)
    (deterred-indicator-calendar-svg--months svg dates start end offset weeks left pitch width font labels)
    (dotimes (weekday 7)
      (when (or (>= pitch 10) (memq weekday '(0 2 4)))
        (let ((label-size (min font (max 8 (1- pitch)))))
          (svg-text svg (aref ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"] weekday)
                    :x (- left 4) :y (+ top (* weekday pitch) (/ side 2.0) (* 0.34 label-size))
                    :text-anchor "end" :font-size label-size :fill labels))))
    (cl-loop for index from start below end
             for day from offset
             for x = (+ left (* pitch (/ day 7)))
             for y = (+ top (* pitch (% day 7)))
             for value = (aref values index)
             for date = (aref dates index)
             do
             (if (null value)
                 ;; Inset the outline so its stroke stays inside the cell.
                 (svg-rectangle svg (+ x 0.5) (+ y 0.5) (1- side) (1- side)
                                :rx 1 :fill "none" :stroke labels :stroke-width 1)
               (let* ((face (deterred-indicator-calendar--value-face value bounds bands))
                      (color (or (gethash face colors)
                                 (puthash face (deterred-indicator-calendar-svg--color face labels) colors))))
                 (svg-rectangle svg x y side side :rx (min 2 (/ side 4.0)) :fill color)))
             (push `((rect (,x . ,y) ,(+ x side -1) . ,(+ y side -1))
                     deterred-indicator-calendar-day
                     (help-echo ,(deterred-indicator-calendar--description date value unit) pointer hand))
                   hotspots))
    (setq hotspots (nreverse hotspots))
    (svg-image svg :scale 1.0 :map hotspots :original-map hotspots)))

(defun deterred-indicator-calendar--read-day ()
  "Inspect a date on the graphical calendar at point."
  (interactive)
  (let* ((image (get-text-property (point) 'display))
         (days (mapcar (lambda (entry) (plist-get (nth 2 entry) 'help-echo))
                       (image-property image :map))))
    (when days
      (message "%s" (completing-read "Inspect date: " (sort days #'string<) nil t)))))

(defun deterred-indicator-calendar--click-day (event)
  "Show the day and measurement at mouse EVENT on a calendar image."
  (interactive "e")
  (let* ((pos (event-start event))
         (image (posn-image pos))
         (xy (posn-object-x-y pos)))
    (when (and image xy)
      (when-let ((hotspot (lookup-image-map (image-property image :map) (car xy) (cdr xy))))
        (message "%s" (plist-get (nth 2 hotspot) 'help-echo))))))

(defvar deterred-indicator-calendar--image-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'deterred-indicator-calendar--read-day)
    (define-key map [deterred-indicator-calendar-day mouse-1] #'deterred-indicator-calendar--click-day)
    map)
  "Key bindings for inspecting the dates in a graphical calendar.")

(defun deterred-indicator-calendar--graphical-p (window)
  "Return non-nil if WINDOW can display SVG calendars."
  (and deterred-indicator-calendar-use-svg
       (display-images-p (window-frame window))
       (image-type-available-p 'svg)))

(defun deterred-indicator-calendar--block (dates start end offset row bounds &optional bands)
  "Insert one labeled calendar for DATES from START inclusive to END exclusive.
OFFSET is the first weekday.  Color ROW using fixed BANDS or observed BOUNDS."
  (insert (aref dates start) " – " (aref dates (1- end)) "\n")
  (let* ((window (or (get-buffer-window (current-buffer)) (selected-window)))
         (image (and (deterred-indicator-calendar--graphical-p window)
                     (deterred-indicator-calendar-svg-image
                      dates start end offset row bounds (window-body-width window t) bands))))
    (if image
        (insert (propertize " " 'display image 'keymap deterred-indicator-calendar--image-map
                            'help-echo "Hover or click to inspect a day, or press RET to choose a date"
                            'rear-nonsticky t)
                "\n")
      (deterred-indicator-calendar--text-grid dates start end offset row bounds bands))))

(defun deterred-indicator-calendar--render (dates offset row bounds &optional bands)
  "Insert a calendar for ROW on consecutive ISO DATES, using BANDS or BOUNDS.
OFFSET is the weekday of the first date, with Monday numbered zero.
A range through the eve of its first anniversary fits in one block.
Split longer ranges at January 1, with partial weeks in both years."
  (unless (zerop (length dates))
    (let* ((date (aref dates 0))
           (year (string-to-number (substring date 0 4)))
           (month (string-to-number (substring date 5 7)))
           (day (string-to-number (substring date 8 10)))
           (first (calendar-absolute-from-gregorian (list month day year)))
           ;; In a non-leap year, adding day 29 to February reaches March 1.
           (anniversary (calendar-absolute-from-gregorian (list month day (1+ year))))
           (days (length dates)))
      (if (<= days (- anniversary first))
          (deterred-indicator-calendar--block dates 0 days offset row bounds bands)
        (let ((start 0))
          (while (< start days)
            (cl-incf year)
            (let ((end (min days (- (calendar-absolute-from-gregorian (list 1 1 year)) first))))
              (deterred-indicator-calendar--block dates start end (mod (+ offset start) 7) row bounds bands)
              (setq start end))))))))

(provide 'deterred-indicator-calendar)
;;; deterred-indicator-calendar.el ends here
