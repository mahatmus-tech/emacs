;;; me-day-draw.el --- The drawing of the day panel -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: calendar, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The day panel is one SVG that fills its window.  This file draws it and
;; reads nothing: a data plist and a size go in, an SVG and its clickable
;; areas come out.  It loads without Org, a frame or a clock, so the
;; layout is tested in batch and rendered to PNG by `make shot'.
;;
;; The data plist has these keys; minutes count from midnight and a TARGET
;; is whatever the panel opens (a marker, a buffer or nil):
;;
;;   :minute     the current minute
;;   :date       "YYYY-MM-DD"
;;   :all-day    list of titles
;;   :events     (:title :start :end :target), by start
;;   :runs       (:title :start)
;;   :closed     (:title :minute :target), by minute
;;   :focus      (:title :project :start :end :target), the stretches clocked
;;               today, by start; :end is nil for the clock that runs
;;   :clock      the stretch of the clock that runs, or nil
;;   :queue      up to 5 (:title :project :reason :target :key)
;;   :more-today tasks for today that are not in the queue
;;   :no-next    non-nil when no project of an area has a NEXT task
;;   :needs      (:title :detail :level :target), level alert, notice, quiet or
;;               late, and :count when the row stands for several things; its target
;;               may also be a command
;;   :milestones (:title :done :total :detail :level :target), level late, risk
;;               or nil
;;   :sprint     (:day N :closed N) or nil
;;   :balance    (:from "YYYY-MM-DD" :before N :open N), the open tasks on the
;;               base day and now, or nil
;;   :heat       84 numbers from a Monday, nil for a day after today
;;   :selected   (TARGET . TITLE) of the area to outline, or nil

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'me-panel-look) ;. the palette every panel shares; it requires nothing

(defvar me/day-font "Adwaita Sans, sans-serif" ;> font-family of the drawing's text
  "Font family of the text of the day panel, as SVG takes it.")

(defvar me/day-mono-font "GeistMono Nerd Font Mono, monospace" ;> the clock, the hours and the counts
  "Monospace font family of the day panel, as SVG takes it.")

(defconst me/day-area-limit 60 ;> `me/day-mode-map' has a click for each
  "How many clickable areas the drawing has at most.")

(defconst me/day-weekday-names ;> Sunday first, as `decode-time' counts; not from the locale
  ["domingo" "segunda-feira" "terça-feira" "quarta-feira" "quinta-feira" "sexta-feira" "sábado"]
  "Names of the weekdays on the panel, Sunday first.")

(defconst me/day-month-names ;> January first
  ["janeiro" "fevereiro" "março" "abril" "maio" "junho" "julho"
   "agosto" "setembro" "outubro" "novembro" "dezembro"]
  "Names of the months on the panel, January first.")

;;; Colours

(defun me/day--blend (under over ratio)
  "Return the colour RATIO of the way from UNDER to OVER.
Both are \"#rrggbb\" strings; the hex numbers are blended directly,
since `color-name-to-rgb' only approximates without a graphic frame."
  (apply #'format "#%02x%02x%02x"
         (mapcar (lambda (at)
                   (let ((a (string-to-number (substring under at (+ at 2)) 16))
                         (b (string-to-number (substring over at (+ at 2)) 16)))
                     (round (+ a (* ratio (- b a))))))
                 '(1 3 5))))

(defun me/day--dark-p (color)
  "Return non-nil when the \"#rrggbb\" COLOR is nearer black than white."
  (< (cl-loop for at in '(1 3 5)
              for weight in '(0.299 0.587 0.114)
              sum (* weight (string-to-number (substring color at (+ at 2)) 16)))
     128))

(defun me/day-colors ()
  "Return the colours of the drawing as a plist, taken from the current theme."
  (let* ((hex (lambda (color fallback)
                (if (and (stringp color) (string-match-p "\\`#[[:xdigit:]]\\{6\\}\\'" color))
                    color
                  fallback)))
         (bg (funcall hex (face-background 'default nil t) "#1c1c1e"))
         (fg (funcall hex (face-foreground 'default nil t) "#f5f5f7"))
         (plan (alist-get 'plan me/panel-colors)))
    (list :bg bg
          :fg fg
          :panel (me/day--blend bg fg 0.05)
          ;; a shade that is only slightly apart, on a dark and on a light theme
          :past (if (me/day--dark-p bg)
                    (me/day--blend bg "#000000" 0.25)
                  (me/day--blend bg fg 0.06))
          :line (me/day--blend bg fg 0.14)
          :muted (me/day--blend bg fg 0.64)
          :soft (me/day--blend bg fg 0.88)
          ;; blocks with white text on them: the blue, darkened
          :event (me/day--blend plan "#000000" 0.28)
          :event-past (me/day--blend plan "#000000" 0.45)
          :plan plan
          :wait (alist-get 'wait me/panel-colors)
          :late (alist-get 'late me/panel-colors)
          :done (alist-get 'done me/panel-colors))))

;;; Text

(defun me/day--fit (text size width &optional mono)
  "Return TEXT cut to WIDTH at font SIZE, ending in … when cut.
Nothing is measured: a character is taken to be 0.52 em wide, 0.60 em
with MONO."
  (let ((room (floor width (* size (if mono 0.60 0.52)))))
    (cond ((<= (length text) room) text)
          ((< room 1) "")
          (t (concat (string-trim-right (substring text 0 (1- room))) "…")))))

(defun me/day--duration (minutes)
  "Return MINUTES as \"48 min\", \"2h\" or \"1h30\"."
  (cond ((< minutes 60) (format "%d min" minutes))
        ((= 0 (% minutes 60)) (format "%dh" (/ minutes 60)))
        (t (format "%dh%02d" (/ minutes 60) (% minutes 60)))))

(defun me/day--clock (minute)
  "Return MINUTE, counted from midnight, as \"HH:MM\"."
  (format "%02d:%02d" (/ minute 60) (% minute 60)))

(defun me/day--date-text (date)
  "Return the \"YYYY-MM-DD\" DATE as \"quinta-feira, 24 de dezembro\"."
  (pcase-let* ((`(,year ,month ,day) (mapcar #'string-to-number (split-string date "-")))
               (weekday (decoded-time-weekday
                         (decode-time (encode-time (list 0 0 12 day month year nil nil t)) t))))
    (format "%s, %d de %s" (aref me/day-weekday-names weekday) day
            (aref me/day-month-names (1- month)))))

(defun me/day--balance-text (balance) ;> "saldo -5 desde 07/12", or nil without a balance
  "Return how the open tasks of BALANCE changed and since when, or nil."
  (when balance
    (let ((from (plist-get balance :from)))
      (format "saldo %+d desde %s/%s" (- (plist-get balance :open) (plist-get balance :before))
              (substring from 8 10) (substring from 5 7)))))

(defun me/day--focus-time (minutes)
  "Return MINUTES of focus as \"48 min\", \"2 h\" or \"2 h 10\"."
  (cond ((< minutes 60) (format "%d min" minutes))
        ((= 0 (% minutes 60)) (format "%d h" (/ minutes 60)))
        (t (format "%d h %02d" (/ minutes 60) (% minutes 60)))))

;;; What the day holds

(defun me/day--till (stretch data)
  "Return the minute STRETCH ends at: the present of DATA while it runs."
  (or (plist-get stretch :end) (plist-get data :minute)))

(defun me/day--focused (data)
  "Return the minutes clocked today in DATA."
  (cl-loop for stretch in (plist-get data :focus)
           sum (max 0 (- (me/day--till stretch data) (plist-get stretch :start)))))

(defun me/day--current (data)
  "Return what DATA says is happening now.
That is (event . EVENT) for the event in progress that started last,
else (clock . STRETCH) for the clock that runs, else (queue . TASK) for
the first task of the queue, else nil."
  (let* ((minute (plist-get data :minute))
         (event (car (last (seq-filter (lambda (e) (and (<= (plist-get e :start) minute)
                                                        (< minute (plist-get e :end))))
                                       (plist-get data :events))))))
    (cond (event (cons 'event event))
          ((plist-get data :clock) (cons 'clock (plist-get data :clock)))
          ((plist-get data :queue) (cons 'queue (car (plist-get data :queue)))))))

(defun me/day--next-event (data)
  "Return the first event of DATA that has not started, or nil."
  (seq-find (lambda (e) (> (plist-get e :start) (plist-get data :minute)))
            (plist-get data :events)))

(defun me/day--hours (data)
  "Return (FIRST . LAST), the hours the timeline of DATA spans.
It is 8 to 19, grown to whole hours that hold every event, closed task,
run, clocked stretch and the present."
  (let* ((minute (plist-get data :minute))
         (events (plist-get data :events))
         (marks (cons minute (mapcar (lambda (c) (plist-get c :minute)) (plist-get data :closed))))
         (starts (append marks
                         (mapcar (lambda (e) (plist-get e :start)) events)
                         (mapcar (lambda (r) (plist-get r :start)) (plist-get data :runs))
                         (mapcar (lambda (f) (plist-get f :start)) (plist-get data :focus))))
         (ends (append marks (mapcar (lambda (e) (plist-get e :end)) events))))
    (cons (min 8 (/ (apply #'min starts) 60))
          (min 24 (max 19 (ceiling (apply #'max ends) 60))))))

(defun me/day--rows (events)
  "Return (ROW . ROWS) for each of EVENTS, which are sorted by start.
ROW is the first row free at the start of the event and ROWS how many
rows the events that overlap, directly or through others, take."
  (let (clusters cluster ends (reach 0))
    (dolist (event events)
      (let ((start (plist-get event :start))
            (end (plist-get event :end)))
        (when (and cluster (>= start reach))
          (push (cons (length ends) (nreverse cluster)) clusters)
          (setq cluster nil ends nil))
        (let ((row (or (seq-position ends start #'<=) (length ends))))
          (if (< row (length ends))
              (setf (nth row ends) end)
            (setq ends (append ends (list end))))
          (push row cluster)
          (setq reach (max reach end)))))
    (when cluster
      (push (cons (length ends) (nreverse cluster)) clusters))
    (mapcan (lambda (c) (mapcar (lambda (row) (cons row (car c))) (cdr c)))
            (nreverse clusters))))

(defun me/day--free (data)
  "Return the free blocks of DATA as (START . END), 15 minutes or longer.
They run from the present to the end of the timeline."
  (let ((cursor (plist-get data :minute))
        (end (* 60 (cdr (me/day--hours data))))
        blocks)
    (dolist (event (append (plist-get data :events) (list (list :start end :end end))))
      (when (>= (- (plist-get event :start) cursor) 15)
        (push (cons cursor (plist-get event :start)) blocks))
      (setq cursor (max cursor (plist-get event :end))))
    (nreverse blocks)))

;;; Layout

(defconst me/day--margin 76) ;> canvas units around the drawing
(defconst me/day--base 640) ;> where the lanes start, below the top block
(defconst me/day--gap 28) ;> between two tiles

(defun me/day--layout (data width height)
  "Return where the parts of DATA go in a drawing of WIDTH by HEIGHT pixels.
The plist is in canvas units: :wide, :vw and :vh the canvas, :hours,
:lanes their number, :lane-height, :lane-tops, :marks-y the row of the
closed tasks and :tiles, a list of (X Y WIDTH HEIGHT) for the queue,
what needs the user, the deliveries and the sprint."
  (let* ((wide (>= (/ (float width) height) 1.25))
         (vw (if wide (max 3840.0 (/ (* 1640.0 width) height)) 2400.0))
         (vh (/ (* vw height) width))
         (lanes (if (plist-get data :runs) 3 2))
         (margin me/day--margin)
         (gap me/day--gap)
         (over (+ me/day--base (* (1- lanes) 34) 66)) ;. what is above the tiles, lanes apart
         ;; the lanes take 63% of the height, and get lower before the
         ;; queue has no room for its five rows of 84 under 120 of heading
         (lane (max 60 (min 190
                            (/ (- (* vh 0.63) me/day--base 136 (* (1- lanes) 34)) lanes)
                            (/ (- vh margin (if wide 540 (+ 540 gap 540)) 70 over) lanes))))
         (marks (+ over (* lanes lane)))
         (top (+ marks 70))
         (full (- vw margin margin))
         (room (- vh margin top)))
    (list :wide wide :vw vw :vh vh
          :hours (me/day--hours data)
          :lanes lanes
          :lane-height lane
          :lane-tops (mapcar (lambda (i) (+ me/day--base (* i (+ lane 34))))
                             (number-sequence 0 (1- lanes)))
          :marks-y marks
          :tiles
          (if wide
              ;; three columns, the deliveries over the sprint in the last
              (let* ((columns (- full gap gap))
                     (a (* columns 0.42))
                     (b (* columns 0.27))
                     (c (* columns 0.31))
                     (half (/ (- room gap) 2.0))
                     (x (+ margin a gap b gap)))
                (list (list margin top a room)
                      (list (+ margin a gap) top b room)
                      (list x top c half)
                      (list x (+ top half gap) c half)))
            ;; the queue on a whole row, the rest under it
            (let* ((half (/ (- room gap) 2.0))
                   (w (/ (- full gap) 2.0))
                   (q (/ (- half gap) 2.0))
                   (y (+ top half gap))
                   (x (+ margin w gap)))
              (list (list margin top full half)
                    (list margin y w half)
                    (list x y w q)
                    (list x (+ y q gap) w q)))))))

;;; Shapes

(defun me/day--box (svg x y width height fill &rest attributes)
  "Add to SVG a rectangle at X, Y of WIDTH by HEIGHT filled with FILL.
ATTRIBUTES are further keywords of `svg-rectangle'."
  (apply #'svg-rectangle svg (round x) (round y) (max 0 (round width)) (max 0 (round height))
         :fill fill attributes))

(cl-defun me/day--write (svg x y text size fill &key weight anchor mono)
  "Add TEXT to SVG with its baseline at X, Y, in SIZE and FILL.
WEIGHT is the font weight, ANCHOR the text anchor and MONO non-nil uses
`me/day-mono-font'."
  (svg-text svg text
            :x (round x) :y (round y)
            :font-family (if mono me/day-mono-font me/day-font)
            :font-size (round size)
            :font-weight (or weight 400)
            :fill fill
            :text-anchor (or anchor "start")))

(defun me/day--wrap (title size width)
  "Return the lines of TITLE at font SIZE in a block of WIDTH, breaking at spaces."
  (let (lines line)
    (dolist (word (split-string title))
      (let ((longer (if line (concat line " " word) word)))
        (if (or (not line) (<= (* (length longer) size 0.52) (- width 30)))
            (setq line longer)
          (push line lines)
          (setq line word))))
    (nreverse (cons (or line "") lines))))

(defun me/day--block-label (svg x y width height title sub ink)
  "Write TITLE in the block of SVG at X, Y of WIDTH by HEIGHT, in INK.
SUB, when there is room, goes at the bottom.  A narrow or low block
stays without text."
  (when (and (>= width 90) (>= height 24))
    (let* ((sub (and (>= height 110) (> width 150) sub))
           (longest (apply #'max 0 (mapcar #'length (split-string title))))
           (size (if (>= height 44) 34 26))
           (size (progn (while (and (> size 24) (> (* longest size 0.52) (- width 30)))
                          (setq size (1- size)))
                        size))
           (room (max 1 (floor (- height (if sub 44 0) 8) (* size 1.18))))
           (lines (me/day--wrap title size width)))
      (when (> (length lines) room)
        (setq lines (append (seq-take lines (1- room))
                            (list (string-join (seq-drop lines (1- room)) " ")))))
      (seq-do-indexed
       (lambda (line i)
         (me/day--write svg (+ x 16)
                        (+ (if (= room 1) (+ y (/ height 2.0) (* size 0.36)) (+ y (* size 1.35)))
                           (* i size 1.18))
                        (me/day--fit line size (- width 28)) size ink :weight 600))
       lines)
      (when (and sub (<= (* (length sub) 26 0.6) (- width 28)))
        (me/day--write svg (+ x 16) (+ y height -16) sub 26 ink :mono t)))))

;;; Top block

(defun me/day--draw-top (svg data layout colors)
  "Draw on SVG the clock, the current item and the next event of DATA.
Return the area of the current item, in a list.
LAYOUT is from `me/day--layout' and COLORS from `me/day-colors'."
  (let* ((wide (plist-get layout :wide))
         (margin me/day--margin)
         (right (- (plist-get layout :vw) margin))
         (x 1240)
         (width (- (if wide (- right 1060) right) x))
         (minute (plist-get data :minute))
         (current (me/day--current data))
         (item (cdr current))
         (event (eq (car current) 'event))
         (next (me/day--next-event data))
         (fg (plist-get colors :fg))
         (muted (plist-get colors :muted))
         (date (string-join (cons (me/day--date-text (plist-get data :date))
                                  (plist-get data :all-day))
                            " · "))
         (title (if item (plist-get item :title) "Nada sugerido"))
         (size (max 64 (min 96 (floor width (* (max 1 (length title)) 0.54)))))
         ;; a title that does not fit takes a second line, at the same size
         (lines (if (<= (* (length title) size 0.52) width)
                    (list title)
                  (let ((wrapped (me/day--wrap title size (+ width 30))))
                    (if (cdr wrapped)
                        (list (car wrapped) (string-join (cdr wrapped) " "))
                      wrapped))))
         (down (if (cdr lines) 36 0))) ;. what is under the title moves this far
    (me/day--write svg margin 350 (me/day--clock minute) 330 fg :weight 700 :mono t)
    (me/day--write svg (+ margin 16) 450 (me/day--fit date 50 (- x margin 40)) 50 muted)
    (me/day--write svg x 150 (pcase (car current) ('event "Agora") ('clock "Em foco") (_ "Sugestão para agora")) 44
                   (plist-get colors (if event :plan :fg)) :weight 700)
    (seq-do-indexed (lambda (line i)
                      (me/day--write svg x (if (= down 0) 262 (+ 228 (* i 70)))
                                     (me/day--fit line size width) size fg :weight 700))
                    lines)
    (cond (event
           (let ((start (plist-get item :start))
                 (end (plist-get item :end))
                 (bar (min width 1000)))
             (me/day--write svg x (+ 340 down) (concat "termina em " (me/day--duration (- end minute)))
                            44 muted)
             (me/day--box svg x (+ 400 down) bar 30 (plist-get colors :line) :rx 15)
             (me/day--box svg x (+ 400 down) (* bar (/ (float (- minute start)) (- end start))) 30
                          (plist-get colors :plan) :rx 15)))
          (item
           (me/day--write svg x (+ 340 down)
                          (me/day--fit (format "%s · %s" (plist-get item :project)
                                               (if (eq (car current) 'clock)
                                                   (concat "há " (me/day--duration
                                                                  (- minute (plist-get item :start))))
                                                 (plist-get item :reason)))
                                       44 width)
                          44 muted)))
    (if wide
        (let ((nx (- right 1000)))
          (me/day--write svg nx 150 "Próximo evento" 44 muted :weight 700)
          (if (not next)
              (me/day--write svg nx 290 "Sem mais eventos hoje" 50 fg)
            (me/day--write svg nx 290 (me/day--duration (- (plist-get next :start) minute))
                           150 fg :weight 700 :mono t)
            (me/day--write svg nx 366 (me/day--fit (plist-get next :title) 50 1000) 50 fg)
            (me/day--write svg nx 430
                           (format "%s–%s" (me/day--clock (plist-get next :start))
                                   (me/day--clock (plist-get next :end)))
                           44 muted :mono t)))
      ;; the progress bar takes the line of an event in progress
      (me/day--write svg x (+ (if event 490 430) down)
                     (if next
                         (me/day--fit (format "%s até %s, %s"
                                              (me/day--duration (- (plist-get next :start) minute))
                                              (plist-get next :title)
                                              (me/day--clock (plist-get next :start)))
                                      44 width)
                       "Sem mais eventos hoje")
                     44 fg))
    (and item (list (list x 100 width (+ 260 down) (plist-get item :target) (plist-get item :title))))))

;;; Timeline

(defun me/day--draw-timeline (svg data layout colors)
  "Draw on SVG the hour scale, the lanes and the marks of DATA.
Return the areas of the events and of the closed tasks.
LAYOUT is from `me/day--layout' and COLORS from `me/day-colors'."
  (let* ((minute (plist-get data :minute))
         (margin me/day--margin)
         (base me/day--base)
         (x0 330)
         (x1 (- (plist-get layout :vw) margin))
         (hours (plist-get layout :hours))
         (from (* 60 (car hours)))
         (span (* 60 (- (cdr hours) (car hours))))
         (at (lambda (m) (+ x0 (* (- m from) (/ (- x1 x0) (float span))))))
         (now-x (funcall at minute))
         (badge (max margin (min (- now-x 84) (- x1 168)))) ;. left of the clock on the now line
         (lane (plist-get layout :lane-height))
         (tops (plist-get layout :lane-tops))
         (height (- (+ (car (last tops)) lane) base))
         (marks (plist-get layout :marks-y))
         (every (max 1 (ceiling (/ 120 (/ (- x1 x0) (float (- (cdr hours) (car hours))))))))
         (fg (plist-get colors :fg))
         (muted (plist-get colors :muted))
         (events (plist-get data :events))
         (on-block "#f5f5f7")
         areas)
    (me/day--box svg x0 (- base 24) (- now-x x0) (+ height 48) (plist-get colors :past))
    (cl-loop for hour from (car hours) to (cdr hours)
             for x = (funcall at (* 60 hour))
             do (me/day--box svg (1- x) (- base 24) 2 (+ height 48) (plist-get colors :line))
             when (and (< hour (cdr hours))
                       (= 0 (% (- hour (car hours)) every))
                       (> (abs (- x now-x)) 130)
                       ;; a label is about 120 wide and the badge 168
                       (or (<= (+ x 130) badge) (>= x (+ badge 168))))
             do (me/day--write svg (+ x 10) (- base 46) (format "%02d:00" hour) 36 muted :mono t))
    (cl-loop for event in events
             for (row . rows) in (me/day--rows events)
             for start = (plist-get event :start)
             for end = (plist-get event :end)
             for a = (funcall at start)
             for width = (- (funcall at end) a)
             for block = (/ (- lane (* (1- rows) 6)) (float rows))
             for y = (+ (nth 0 tops) (* row (+ block 6)))
             do (me/day--box svg (+ a 2) y (- width 4) block
                             (plist-get colors (if (<= end minute) :event-past :event)) :rx 12)
             (push (list (+ a 2) y (- width 4) block (plist-get event :target) (plist-get event :title))
                   areas)
             (me/day--block-label svg a y width block (plist-get event :title)
                                  (and (= rows 1) (format "%s–%s" (me/day--clock start) (me/day--clock end)))
                                  on-block))
    (pcase-dolist (`(,start . ,end) (me/day--free data))
      (let* ((now (= start minute))
             (suggested (and now (car (plist-get data :queue))))
             (a (funcall at start))
             (width (- (funcall at end) a)))
        (apply #'me/day--box svg (+ a 4) (+ (nth 1 tops) 2) (- width 8) (- lane 4)
               (plist-get colors (if now :fg :bg))
               :rx 12 :stroke (plist-get colors (if now :fg :muted)) :stroke-width (if now 4 3)
               (if now (list :fill-opacity 0.14) (list :stroke-dasharray "14 10")))
        (me/day--block-label svg (+ a 4) (nth 1 tops) (- width 8) lane
                             (if suggested (plist-get suggested :title) "livre")
                             (me/day--duration (- end start))
                             (if now fg muted))))
    (dolist (stretch (plist-get data :focus)) ;. the past half of the lane
      (let* ((till (min minute (me/day--till stretch data)))
             (a (min (funcall at (plist-get stretch :start)) (- now-x 6)))
             (width (max 6 (- (funcall at till) a)))
             (y (+ (nth 1 tops) 2)))
        (apply #'me/day--box svg a y width (- lane 4) fg
               :rx 10 (and (plist-get stretch :end) (list :fill-opacity 0.55)))
        (push (list a y width (- lane 4) (plist-get stretch :target) (plist-get stretch :title))
              areas)
        (me/day--block-label svg a y width (- lane 4) (plist-get stretch :title)
                             (me/day--duration (- till (plist-get stretch :start)))
                             (plist-get colors :bg))))
    (when-let* ((runs (seq-take (plist-get data :runs) 4)))
      (let ((block (/ (- lane (* (1- (length runs)) 6)) (float (length runs)))))
        (seq-do-indexed
         (lambda (run i)
           (let* ((a (funcall at (plist-get run :start)))
                  (width (- now-x a))
                  (y (+ (nth 2 tops) (* i (+ block 6)))))
             (me/day--box svg a y width block (plist-get colors (if (= i 0) :event-past :event)) :rx 8)
             (when (>= block 24)
               (me/day--write svg (+ a 14) (+ y (/ block 2.0) 11)
                              (me/day--fit (plist-get run :title) 30 (- width 20))
                              30 on-block :weight 600))))
         runs)))
    (dolist (task (plist-get data :closed))
      (let ((x (funcall at (plist-get task :minute))))
        (svg-circle svg (round x) (round marks) 15 :fill (plist-get colors :done))
        (push (list (- x 15) (- marks 15) 30 30 (plist-get task :target) (plist-get task :title))
              areas)))
    (let* ((count (length (plist-get data :closed)))
           (focused (me/day--focused data))
           (text (string-join
                  (delq nil (list (and (> count 0)
                                       (format (if (= count 1) "%d concluída hoje" "%d concluídas hoje")
                                               count))
                                  (and (> focused 0)
                                       (concat (me/day--focus-time focused) " de foco"))))
                  " · "))
           (fits (< (+ now-x 30 (* (length text) 34 0.52)) x1)))
      (unless (string-empty-p text)
        (me/day--write svg (+ now-x (if fits 30 -30)) (+ marks 12) text 34 muted
                       :anchor (if fits "start" "end"))))
    (me/day--box svg (- now-x 3) (- base 90) 6 (+ (- marks base) 120) fg)
    (me/day--box svg badge (- base 104) 168 64 fg :rx 12)
    (me/day--write svg (+ badge 84) (- base 58) (me/day--clock minute) 44 (plist-get colors :bg)
                   :weight 700 :anchor "middle" :mono t)
    (cl-loop for name in '("Agenda" "Foco" "Agentes")
             for top in tops
             do (me/day--write svg (- x0 30) (+ top (/ lane 2.0) 12) name 38 muted
                               :weight 600 :anchor "end"))
    (me/day--write svg (- x0 30) (+ marks 12) "Feito" 38 muted :weight 600 :anchor "end")
    (nreverse areas)))

;;; Tiles

(defun me/day--tile (svg layout colors index title &optional right)
  "Draw on SVG the panel of tile INDEX with TITLE, and RIGHT at its right.
Return (X Y WIDTH): the left of its content, its top and the width of its
content.  LAYOUT is from `me/day--layout' and COLORS from
`me/day-colors'."
  (pcase-let ((`(,x ,y ,width ,height) (nth index (plist-get layout :tiles))))
    (me/day--box svg x y width height (plist-get colors :panel) :rx 18)
    (me/day--write svg (+ x 44) (+ y 70) title 40 (plist-get colors :muted) :weight 600)
    (when right
      (me/day--write svg (+ x width -44) (+ y 70)
                     (me/day--fit right 34 (- width 100 (* (length title) 40 0.52)))
                     34 (plist-get colors :muted) :anchor "end"))
    (list (+ x 44) y (- width 88))))

(defun me/day--tile-rows (items layout lowest index)
  "Return (SHOWN . STEP) for the ITEMS of the tile INDEX of LAYOUT.
SHOWN are the first items that get a whole row of at least LOWEST units,
and STEP the height of each row."
  (let* ((room (- (nth 3 (nth index (plist-get layout :tiles))) 120))
         (count (max 0 (min (length items) (floor room lowest)))))
    (cons (seq-take items count) (min 130 (/ room (float (max count 1)))))))

(defun me/day--row-areas (items x y width step)
  "Return the areas of the rows of ITEMS in a tile.
X and Y are those of `me/day--tile', WIDTH its content and STEP the
height of a row."
  (seq-map-indexed (lambda (item i)
                     (list x (+ y 104 (* i step)) width (- (min step 110) 2)
                           (plist-get item :target) (plist-get item :title)))
                   items))

(defun me/day--draw-queue (svg data layout colors)
  "Draw on SVG the queue tile of DATA and return its areas.
LAYOUT is from `me/day--layout' and COLORS from `me/day-colors'."
  (let* ((more (or (plist-get data :more-today) 0))
         (right (string-join (delq nil (list (and (> more 0) (format "+%d hoje" more))
                                             (and (plist-get data :no-next) "sem NEXT")))
                             " · "))
         (muted (plist-get colors :muted)))
    (pcase-let* ((`(,x ,y ,width) (me/day--tile svg layout colors 0 "Fila sugerida" right))
                 (`(,shown . ,step) (me/day--tile-rows (plist-get data :queue) layout 84 0))
                 (two-lines (>= step 110)))
      (unless (plist-get data :queue)
        (me/day--write svg x (+ y 150) "Nada na fila" 36 muted))
      (seq-do-indexed
       (lambda (task i)
         (let* ((baseline (+ y 150 (* i step)))
                (first (= i 0))
                (reason (plist-get task :reason))
                ;; on one line the reason takes its own length, the title the rest
                (side (min (/ width 2.0) (* (length reason) 32 0.52))))
           (me/day--write svg x baseline (number-to-string (1+ i)) 34
                          (if first (plist-get colors :fg) muted) :weight 600 :mono t)
           (me/day--write svg (+ x 50) baseline
                          (me/day--fit (plist-get task :title) 40
                                       (if two-lines (- width 50) (- width 50 side 24)))
                          40 (plist-get colors (if first :fg :soft)) :weight (if first 700 400))
           (if two-lines
               (me/day--write svg (+ x 50) (+ baseline 44) (me/day--fit reason 32 (- width 50))
                              32 muted)
             (me/day--write svg (+ x width) baseline (me/day--fit reason 32 (1+ side))
                            32 muted :anchor "end"))))
       shown)
      (me/day--row-areas shown x y width step))))

(defun me/day--draw-needs (svg data layout colors)
  "Draw on SVG the tile of what needs the user in DATA and return its areas.
LAYOUT is from `me/day--layout' and COLORS from `me/day-colors'."
  (let ((needs (plist-get data :needs))
        (muted (plist-get colors :muted)))
    (pcase-let* ((`(,x ,y ,width) (me/day--tile svg layout colors 1 "Precisa de você"
                                                (and needs ;. a row may count for many
                                                     (number-to-string
                                                      (cl-loop for need in needs
                                                               sum (or (plist-get need :count) 1))))))
                 (`(,shown . ,step) (me/day--tile-rows needs layout 110 1)))
      (unless needs
        (me/day--write svg x (+ y 150) "Nada espera você" 36 muted))
      (seq-do-indexed
       (lambda (need i)
         (let ((baseline (+ y 150 (* i step))))
           (me/day--box svg x (- baseline 38) 10 88
                        (plist-get colors (if (eq (plist-get need :level) 'late) :late :wait))
                        :rx 5)
           (me/day--write svg (+ x 36) baseline
                          (me/day--fit (plist-get need :title) 40 (- width 36))
                          40 (plist-get colors :fg) :weight (if (= i 0) 600 400))
           (me/day--write svg (+ x 36) (+ baseline 46)
                          (me/day--fit (plist-get need :detail) 32 (- width 36)) 32 muted)))
       shown)
      (me/day--row-areas shown x y width step))))

(defun me/day--draw-milestones (svg data layout colors)
  "Draw on SVG the deliveries tile of DATA and return its areas.
LAYOUT is from `me/day--layout' and COLORS from `me/day-colors'."
  (let ((muted (plist-get colors :muted)))
    (pcase-let* ((`(,x ,y ,width) (me/day--tile svg layout colors 2 "Entregas"))
                 (`(,shown . ,step) (me/day--tile-rows (plist-get data :milestones) layout 100 2))
                 (longest (apply #'max 1 (mapcar (lambda (m) (length (plist-get m :detail)))
                                                 shown)))
                 ;; a detail so long that the bar would get under 200 is written smaller
                 (size (min 32 (floor (- width 350) (* 0.52 longest))))
                 ;; one length for every bar: right of it go the detail and the count
                 (bar (- width 150 (* size 0.52 longest))))
      (unless (plist-get data :milestones)
        (me/day--write svg x (+ y 150) "Nenhum marco aberto" 36 muted))
      (seq-do-indexed
       (lambda (milestone i)
         (let* ((baseline (+ y 150 (* i step)))
                (level (plist-get milestone :level))
                (late (eq level 'late))
                (done (plist-get milestone :done))
                (total (plist-get milestone :total)))
           (me/day--write svg x baseline
                          (me/day--fit (plist-get milestone :title) 40 width)
                          40 (plist-get colors :fg))
           (me/day--box svg x (+ baseline 24) bar 16 (plist-get colors :line) :rx 8)
           (when (> done 0)
             (me/day--box svg x (+ baseline 24) (* bar (/ (float done) total)) 16
                          (plist-get colors (pcase level ('late :late) ('risk :wait) (_ :plan)))
                          :rx 8))
           (me/day--write svg (+ x width -120) (+ baseline 42) (plist-get milestone :detail) size
                          (if late (plist-get colors :late) muted) ;. only a late mark is coloured text
                          :weight (if level 600 400) :anchor "end")
           (me/day--write svg (+ x width) (+ baseline 42) (format "%d/%d" done total) 32 muted
                          :anchor "end" :mono t)))
       shown)
      (me/day--row-areas shown x y width step))))

(defun me/day--draw-sprint (svg data layout colors)
  "Draw on SVG the sprint tile of DATA: the count left, the heatmap right.
LAYOUT is from `me/day--layout' and COLORS from `me/day-colors'."
  (let ((sprint (plist-get data :sprint))
        (balance (me/day--balance-text (plist-get data :balance))))
    (pcase-let* ((`(,x ,y ,width)
                  (me/day--tile svg layout colors 3 "Sprint"
                                (and sprint (format "dia %d de 14" (plist-get sprint :day)))))
                 ;; 12 weeks of 7 days, in the height of half a column
                 (square (min 40 (- (/ (- (nth 3 (nth 3 (plist-get layout :tiles))) 130) 7.0) 6)
                              (- (/ (* width 0.6) 12.0) 6))))
      (when sprint
        (let ((closed (plist-get sprint :closed)))
          ;; with a balance the count is smaller: a low tile has no room for three lines, and it would touch the title
          (me/day--write svg x (+ y (if balance 156 180)) (number-to-string closed) (if balance 92 120)
                         (plist-get colors :fg) :weight 700 :mono t)
          (me/day--write svg x (+ y (if balance 202 232)) (if (= closed 1) "tarefa fechada" "tarefas fechadas")
                         36 (plist-get colors :muted))))
      (when balance ;. under the count, at its place without a sprint
        (me/day--write svg x (+ y (if sprint 242 180)) balance 32 (plist-get colors :muted)))
      (when (>= square 10)
        (let ((left (- (+ x width) (* 12 (+ square 6)) -6)))
          (seq-do-indexed
           (lambda (count i)
             (when count
               (me/day--box svg (+ left (* (/ i 7) (+ square 6))) (+ y 104 (* (% i 7) (+ square 6)))
                            square square
                            (if (= count 0)
                                (plist-get colors :line)
                              (me/day--blend (plist-get colors :line) (plist-get colors :done)
                                             (/ (min count 4) 4.0)))
                            :rx 5)))
           (plist-get data :heat)))))))

;;; The drawing

(defun me/day--outline (svg areas selected colors)
  "Draw on SVG an outline around the area of AREAS that SELECTED names.
SELECTED is (TARGET . TITLE) or nil, and COLORS from `me/day-colors'."
  (when-let* ((area (seq-find (lambda (a) (and (equal (nth 4 a) (car selected))
                                               (equal (nth 5 a) (cdr selected))))
                              areas)))
    (pcase-let ((`(,x ,y ,w ,h . ,_) area))
      (me/day--box svg (- x 8) (- y 8) (+ w 16) (+ h 16) "none"
                   :class "me-day-selected" :rx 14
                   :stroke (plist-get colors :fg) :stroke-width 6))))

(defun me/day-draw (data width height colors)
  "Return (SVG . AREAS), the drawing of the day DATA.
WIDTH and HEIGHT are the pixels of the SVG and COLORS the plist of
`me/day-colors'."
  (let* ((layout (me/day--layout data width height))
         (vw (plist-get layout :vw))
         (vh (plist-get layout :vh))
         (svg (svg-create width height :viewBox (format "0 0 %d %d" (round vw) (round vh)))))
    (me/day--box svg 0 0 vw vh (plist-get colors :bg))
    (let* ((top (me/day--draw-top svg data layout colors))
           (timeline (me/day--draw-timeline svg data layout colors))
           (queue (me/day--draw-queue svg data layout colors))
           (needs (me/day--draw-needs svg data layout colors))
           (milestones (me/day--draw-milestones svg data layout colors))
           (scale (/ width vw)))
      (me/day--draw-sprint svg data layout colors)
      (me/day--outline svg (append queue needs milestones timeline top) ;. TOP last: it repeats a row below
                       (plist-get data :selected) colors)
      (cons svg
            ;; the tiles first: the cut at the limit drops events, not tasks
            (mapcar (pcase-lambda (`(,x ,y ,w ,h ,target ,title))
                      (list (floor (* x scale)) (floor (* y scale))
                            (max 1 (floor (* w scale))) (max 1 (floor (* h scale)))
                            target title))
                    (seq-take (append top queue needs milestones timeline) me/day-area-limit))))))

(provide 'me-day-draw)
;;; me-day-draw.el ends here
