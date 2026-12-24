;;; me-day-draw-tests.el --- Tests for me-day-draw -*- lexical-binding: t -*-

;; Run:  make test

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'dom)
(require 'me-day-draw)
(require 'me-day-sample)

(ert-deftest me-day-draw-blend ()
  (should (equal (me/day--blend "#000000" "#ffffff" 0) "#000000"))
  (should (equal (me/day--blend "#000000" "#ffffff" 0.5) "#808080"))
  (should (equal (me/day--blend "#000000" "#ffffff" 1) "#ffffff")))

(ert-deftest me-day-draw-colors-fall-back-in-batch ()
  "Without a frame the default face has no hex colours."
  (let ((colors (me/day-colors)))
    (should (equal (plist-get colors :bg) "#1c1c1e"))
    (should (equal (plist-get colors :fg) "#f5f5f7"))
    (should (equal (plist-get colors :wait) (alist-get 'wait me/panel-colors)))))

(ert-deftest me-day-draw-past-follows-the-background ()
  (cl-letf (((symbol-function 'face-background) (lambda (&rest _) "#ffffff"))
            ((symbol-function 'face-foreground) (lambda (&rest _) "#000000")))
    (should (string< "#e8e8e8" (plist-get (me/day-colors) :past))))
  (should (string< (plist-get (me/day-colors) :past) "#1c1c1e")))

(defun me-day-draw-tests--fills (data class)
  "Return the fills of the elements of tag CLASS in the drawing of DATA."
  (mapcar (lambda (node) (dom-attr node 'fill))
          (dom-by-tag (car (me/day-draw data 3840 2064 (me/day-colors))) class)))

(defun me-day-draw-tests--rects (data &rest attributes)
  "Return the fills of the rectangles of DATA that have every of ATTRIBUTES.
ATTRIBUTES are attribute names and their values."
  (let (fills)
    (dolist (rect (dom-by-tag (car (me/day-draw data 3840 2064 (me/day-colors))) 'rect)
                  (nreverse fills))
      (when (cl-loop for (name value) on attributes by #'cddr
                     always (equal (dom-attr rect name) value))
        (push (dom-attr rect 'fill) fills)))))

(ert-deftest me-day-draw-closed-and-heat-are-green ()
  (let ((done (alist-get 'done me/panel-colors)))
    (should (equal (seq-uniq (me-day-draw-tests--fills me/day-sample 'circle)) (list done)))
    (should (member (me/day--blend (plist-get (me/day-colors) :line) done 1.0)
                    (me-day-draw-tests--rects me/day-sample 'rx 5)))))

(ert-deftest me-day-draw-risk-is-amber-and-late-red ()
  (let ((line (plist-get (me/day-colors) :line))
        (late '(:title "a" :done 1 :total 2 :detail "atrasado há 1 dia" :level late))
        (risk '(:title "b" :done 1 :total 4 :detail "6 dias · em risco" :level risk))
        (pace '(:title "c" :done 1 :total 8 :detail "12 dias · no ritmo")))
    (should (equal (me-day-draw-tests--rects
                    (me-day-draw-tests--with :milestones (list late risk)) 'height 16 'rx 8)
                   (list line (alist-get 'late me/panel-colors)
                         line (alist-get 'wait me/panel-colors))))
    (should (equal (me-day-draw-tests--rects
                    (me-day-draw-tests--with :milestones (list pace)) 'height 16 'rx 8)
                   (list line (alist-get 'plan me/panel-colors))))))

(ert-deftest me-day-draw-waiting-is-amber-and-late-row-red ()
  (let ((data (me-day-draw-tests--with
               :needs '((:title "agente" :detail "d" :level alert)
                        (:title "5 atrasados" :detail "d" :level late :count 5)))))
    (should (equal (me-day-draw-tests--rects data 'width 10)
                   (list (alist-get 'wait me/panel-colors) (alist-get 'late me/panel-colors))))))

(ert-deftest me-day-draw-outline-has-the-text-colour ()
  (let ((outline (car (me-day-draw-tests--outlines
                       (me-day-draw-tests--with :selected (cons nil "Checkout novo")) 3840 2064))))
    (should (equal (dom-attr outline 'stroke) (plist-get (me/day-colors) :fg)))))

(ert-deftest me-day-draw-fit ()
  (should (equal (me/day--fit "curto" 40 1000) "curto"))
  (let ((cut (me/day--fit "um título bem comprido demais" 40 200)))
    (should (string-suffix-p "…" cut))
    (should (<= (length cut) (floor 200 (* 40 0.52)))))
  (should (<= (length (me/day--fit "abcdef" 40 100 t)) (floor 100 (* 40 0.6))))
  (should (equal (me/day--fit "abcdef" 40 5) "")))

;;; Layout and timeline

(defconst me-day-draw-tests--sizes '((3840 . 2064) (2560 . 1380) (2560 . 1010) (1900 . 2064) (1280 . 1380)))

(defun me-day-draw-tests--tiles-top (layout)
  "Return the top of the tiles of LAYOUT, in canvas units."
  (nth 1 (car (plist-get layout :tiles))))

(defun me-day-draw-tests--with (&rest changes)
  "Return the sample day with the CHANGES, keys and values, applied."
  (let ((data (copy-sequence me/day-sample)))
    (while changes
      (setq data (plist-put data (pop changes) (pop changes))))
    data))

(defun me-day-draw-tests--xml (data &optional width height)
  "Return the drawing of DATA at WIDTH and HEIGHT as XML text.
The numeric entities `svg.el' writes for non-ASCII are decoded.
Before Emacs 31 `svg-print' puts a space before each text, dropped here."
  (with-temp-buffer
    (svg-print (car (me/day-draw data (or width 3840) (or height 2064) (me/day-colors))))
    (goto-char (point-min))
    (while (search-forward "> " nil t) (replace-match ">"))
    (replace-regexp-in-string "&#\\([0-9]+\\);"
                              (lambda (entity)
                                (string (string-to-number (substring entity 2 -1))))
                              (buffer-string) t t)))

(ert-deftest me-day-draw-hour-range ()
  (should (equal (me/day--hours me/day-sample) '(8 . 19)))
  (should (equal (me/day--hours (me-day-draw-tests--with
                                 :events '((:title "cedo" :start 390 :end 420)
                                           (:title "tarde" :start 1200 :end 1260))))
                 '(6 . 21))))

(ert-deftest me-day-draw-all-day-beside-the-date ()
  (should (string-match-p "quinta-feira, 24 de dezembro · Feriado"
                          (me-day-draw-tests--xml
                           (me-day-draw-tests--with :all-day '("Feriado"))))))

(ert-deftest me-day-draw-rows ()
  "Overlapping events take two rows; a third that touches neither takes the first."
  (should (equal (me/day--rows '((:start 840 :end 900)
                                 (:start 870 :end 930)
                                 (:start 960 :end 990)))
                 '((0 . 2) (1 . 2) (0 . 1))))
  (should (equal (mapcar #'car (me/day--rows '((:start 540 :end 600)
                                               (:start 570 :end 660)
                                               (:start 630 :end 690))))
                 '(0 1 0))))

(ert-deftest me-day-draw-free-blocks ()
  (should (equal (me/day--free me/day-sample)
                 '((642 . 690) (720 . 840) (930 . 1020) (1050 . 1140)))))

(ert-deftest me-day-draw-duration ()
  (should (equal (me/day--duration 48) "48 min"))
  (should (equal (me/day--duration 120) "2h"))
  (should (equal (me/day--duration 90) "1h30"))
  (should (equal (me/day--duration 65) "1h05")))

(ert-deftest me-day-draw-top-block ()
  (let ((xml (me-day-draw-tests--xml me/day-sample)))
    (dolist (text '("10:42" "quinta-feira, 24 de dezembro" "Sugestão para agora"
                    "Corrigir cálculo de frete" "48 min" "11:30–12:00" "Agentes"))
      (should (string-match-p (regexp-quote text) xml)))))

(ert-deftest me-day-draw-event-in-progress ()
  (let ((xml (me-day-draw-tests--xml (me-day-draw-tests--with :minute 860))))
    (should (string-match-p ">Agora<" xml))
    (should (string-match-p "termina em 40 min" xml))))

(ert-deftest me-day-draw-no-event-left ()
  (should (string-match-p "Sem mais eventos hoje"
                          (me-day-draw-tests--xml (me-day-draw-tests--with :minute 1100)))))

(ert-deftest me-day-draw-without-runs ()
  (should-not (string-match-p "Agentes" (me-day-draw-tests--xml (me-day-draw-tests--with :runs nil)))))

(ert-deftest me-day-draw-lanes-stay-above-tiles ()
  ;. the last two are almost wide, where the room is the tightest
  (dolist (size (append me-day-draw-tests--sizes '((1240 . 1000) (1249 . 1000))))
    (let ((layout (me/day--layout me/day-sample (car size) (cdr size))))
      (should (< (+ (plist-get layout :marks-y) 30) (me-day-draw-tests--tiles-top layout))))))

(ert-deftest me-day-draw-narrow-event-line-clears-the-bar ()
  (should (string-match-p "y=\"490\"[^>]*>48 min\\|y=\"490\"[^>]*>.* até "
                          (me-day-draw-tests--xml (me-day-draw-tests--with :minute 860) 1280 1380))))

;;; Tiles and areas

(defun me-day-draw-tests--areas (data width height)
  "Return the areas of the drawing of DATA at WIDTH and HEIGHT."
  (cdr (me/day-draw data width height (me/day-colors))))

(defun me-day-draw-tests--overlap-p (a b)
  "Non-nil when the areas A and B share a point."
  (pcase-let ((`(,x ,y ,w ,h . ,_) a)
              (`(,x2 ,y2 ,w2 ,h2 . ,_) b))
    (and (< x (+ x2 w2)) (< x2 (+ x w)) (< y (+ y2 h2)) (< y2 (+ y h)))))

(ert-deftest me-day-draw-tiles ()
  (let ((xml (me-day-draw-tests--xml me/day-sample)))
    (dolist (text '("Fila sugerida" "Revisar MR do checkout" "prioridade A"
                    "Precisa de você" "agente espera você" "Entregas" "Checkout novo"
                    "6 dias · em risco" "13/21" "Sprint" "dia 4 de 14" "tarefas fechadas"))
      (should (string-match-p (regexp-quote text) xml))))
  (should-not (string-match-p "Inbox" (me-day-draw-tests--xml (me-day-draw-tests--with :needs nil :inbox 63))))
  (should (string-match-p "[+]2 hoje"
                          (me-day-draw-tests--xml (me-day-draw-tests--with :more-today 2)))))

(ert-deftest me-day-draw-needs-total-sums-the-counts ()
  (let ((xml (me-day-draw-tests--xml
              (me-day-draw-tests--with
               :needs '((:title "36 perguntas" :detail "OpenSpec" :level notice :count 36)
                        (:title "40 changes" :detail "OpenSpec" :level notice :count 40))))))
    (should (string-match-p ">76<" xml))))

(ert-deftest me-day-draw-says-sem-next ()
  (should-not (string-match-p "sem NEXT" (me-day-draw-tests--xml me/day-sample)))
  (should (string-match-p ">sem NEXT<"
                          (me-day-draw-tests--xml (me-day-draw-tests--with :no-next t))))
  (dolist (size '((2536 . 1340) (1268 . 1340))) ;. the notice comes last, so it is the first to be cut
    (should (string-match-p
             "12 hoje · sem NEXT"
             (me-day-draw-tests--xml
              (me-day-draw-tests--with :more-today 12 :no-next t)
              (car size) (cdr size))))))

(ert-deftest me-day-draw-areas-inside-and-apart ()
  (dolist (size me-day-draw-tests--sizes)
    (dolist (minute '(642 860))
      (let* ((areas (me-day-draw-tests--areas (me-day-draw-tests--with :minute minute)
                                              (car size) (cdr size)))
             (tiles-top (let ((layout (me/day--layout me/day-sample (car size) (cdr size))))
                          (* (me-day-draw-tests--tiles-top layout) (/ (car size) (plist-get layout :vw)))))
             (rows (seq-filter (lambda (a) (>= (nth 1 a) tiles-top)) areas)))
        (should areas)
        (should (<= (length areas) 40))
        (dolist (area areas)
          (pcase-let ((`(,x ,y ,w ,h . ,_) area))
            (should (and (>= x 0) (>= y 0) (> w 0) (> h 0)
                         (<= (+ x w) (car size)) (<= (+ y h) (cdr size))))))
        (should (>= (length rows) 6))
        (cl-loop for (row . rest) on rows
                 do (should-not (seq-find (lambda (other) (me-day-draw-tests--overlap-p row other))
                                          rest)))))))

(ert-deftest me-day-draw-areas-cover-each-kind ()
  (let ((titles (mapcar (lambda (a) (nth 5 a))
                        (me-day-draw-tests--areas me/day-sample 3840 2064))))
    (dolist (title '("Corrigir cálculo de frete" "Daily do time" "Publicar a versão"
                     "Migrar tabela de clientes" "Acesso ao painel do fornecedor" "Checkout novo"))
      (should (member title titles)))))

(ert-deftest me-day-draw-areas-have-a-limit ()
  (let ((events (mapcar (lambda (i) (list :title (format "e%d" i) :start (+ 480 (* 10 i)) :end (+ 490 (* 10 i))))
                        (number-sequence 0 79))))
    (should (= me/day-area-limit (length (me-day-draw-tests--areas (me-day-draw-tests--with :events events) 3840 2064))))))

(ert-deftest me-day-draw-cut-title-is-whole-in-its-area ()
  (let* ((long (concat "Tarefa " (make-string 200 ?x) " fim"))
         (data (me-day-draw-tests--with :queue (list (list :title long :project "p" :reason "r"))))
         (xml (me-day-draw-tests--xml data)))
    (should-not (string-match-p (regexp-quote long) xml))
    (should (seq-find (lambda (a) (equal (nth 5 a) long))
                      (me-day-draw-tests--areas data 3840 2064)))))

(defun me-day-draw-tests--outlines (data width height)
  "Return the outlines of a selection in the drawing of DATA at WIDTH and HEIGHT."
  (dom-by-class (car (me/day-draw data width height (me/day-colors))) "me-day-selected"))

(ert-deftest me-day-draw-selected-item-is-outlined ()
  "A row of each tile and an event: the outline is around it, inside the drawing."
  (dolist (size '((3840 . 2064) (1280 . 1380))) ;. wide and narrow
    (dolist (title '("Revisar MR do checkout" "relatorios" "Checkout novo" "Entrevista"))
      (let* ((data (me-day-draw-tests--with :selected (cons nil title)))
             (outlines (me-day-draw-tests--outlines data (car size) (cdr size)))
             (layout (me/day--layout data (car size) (cdr size)))
             (area (seq-find (lambda (a) (equal (nth 5 a) title))
                             (me-day-draw-tests--areas data (car size) (cdr size)))))
        (should (= (length outlines) 1))
        (let* ((scale (/ (car size) (float (plist-get layout :vw))))
               (x (dom-attr (car outlines) 'x))
               (y (dom-attr (car outlines) 'y))
               (w (dom-attr (car outlines) 'width))
               (h (dom-attr (car outlines) 'height)))
          (should (and (>= x 0) (>= y 0)
                       (<= (+ x w) (plist-get layout :vw))
                       (<= (+ y h) (plist-get layout :vh))))
          (should (<= (* x scale) (nth 0 area)))
          (should (<= (* y scale) (nth 1 area)))
          (should (>= (* (+ x w) scale) (+ (nth 0 area) (nth 2 area))))
          (should (>= (* (+ y h) scale) (+ (nth 1 area) (nth 3 area)))))))))

(ert-deftest me-day-draw-selection-changes-nothing-else ()
  (let ((selected (me-day-draw-tests--with :selected (cons nil "Checkout novo"))))
    (should-not (me-day-draw-tests--outlines me/day-sample 3840 2064))
    (should-not (me-day-draw-tests--outlines
                 (me-day-draw-tests--with :selected (cons nil "nada disso")) 3840 2064))
    (should (equal (me-day-draw-tests--areas selected 3840 2064)
                   (me-day-draw-tests--areas me/day-sample 3840 2064)))
    (should (equal (replace-regexp-in-string "<rect[^>]*me-day-selected[^>]*>\\(</rect>\\)?[ \n]*" ""
                                             (me-day-draw-tests--xml selected))
                   (me-day-draw-tests--xml me/day-sample)))))

(ert-deftest me-day-draw-empty-day ()
  (dolist (size me-day-draw-tests--sizes)
    (let ((xml (me-day-draw-tests--xml '(:minute 642 :date "2026-12-24") (car size) (cdr size))))
      (dolist (text '("10:42" "Nada sugerido" "Nada na fila" "Nada espera você"
                      "Nenhum marco aberto" "Sem mais eventos hoje"))
        (should (string-match-p text xml))))))

(ert-deftest me-day-draw-heat-without-sprint ()
  (let ((xml (me-day-draw-tests--xml (list :minute 642 :date "2026-12-24"
                                           :heat (plist-get me/day-sample :heat)))))
    (should (= 84 (length (plist-get me/day-sample :heat))))
    (should (= 81 (1- (length (split-string xml "rx=\"5\"")))))
    (should-not (string-match-p "dia [0-9]+ de 14" xml))))

(ert-deftest me-day-draw-hour-label-stays-clear-of-the-clock ()
  (let ((xml (me-day-draw-tests--xml (me-day-draw-tests--with :minute 870))))
    (should-not (string-match-p ">14:00<" xml))
    (should (string-match-p ">13:00<" xml))))

;;; The layout of the tiles

(defun me-day-draw-tests--cases ()
  "Return (DATA WIDTH HEIGHT) for each size, with and without agent runs."
  (mapcan (lambda (size)
            (mapcar (lambda (data) (list data (car size) (cdr size)))
                    (list me/day-sample (me-day-draw-tests--with :runs nil))))
          me-day-draw-tests--sizes))

(ert-deftest me-day-draw-tiles-fill-the-rest ()
  (pcase-dolist (`(,data ,width ,height) (me-day-draw-tests--cases))
    (let* ((layout (me/day--layout data width height))
           (tiles (plist-get layout :tiles))
           (under (+ (plist-get layout :marks-y) 15))
           (margin me/day--margin)
           (bottom (- (plist-get layout :vh) margin)))
      (should (= 4 (length tiles)))
      (cl-loop for (tile . rest) on tiles
               do (pcase-let ((`(,x ,y ,w ,h) tile))
                    (should (and (>= x margin) (> w 0) (> h 0)))
                    (should (<= (+ x w) (+ (- (plist-get layout :vw) margin) 0.5)))
                    (should (<= (+ y h) (+ bottom 0.5)))
                    (should (>= y under)))
               (should-not (seq-find (lambda (other) (me-day-draw-tests--overlap-p tile other)) rest)))
      ;; no strip under the closed tasks, and the columns end at the margin
      (should (<= (- (me-day-draw-tests--tiles-top layout) under) margin))
      (should (< (abs (- bottom (apply #'max (mapcar (lambda (tile) (+ (nth 1 tile) (nth 3 tile))) tiles))))
                 0.5)))))

(ert-deftest me-day-draw-rows-lie-inside-their-tile ()
  (pcase-dolist (`(,data ,width ,height) (me-day-draw-tests--cases))
    (let* ((layout (me/day--layout data width height))
           (scale (/ width (float (plist-get layout :vw))))
           (top (* scale (me-day-draw-tests--tiles-top layout)))
           (rows (seq-filter (lambda (a) (>= (nth 1 a) (1- top)))
                             (me-day-draw-tests--areas data width height))))
      (should rows)
      (dolist (row rows)
        (pcase-let ((`(,x ,y ,w ,h . ,_) row))
          (should (seq-find (pcase-lambda (`(,tx ,ty ,tw ,th))
                              (and (>= x (1- (* scale tx))) (>= y (1- (* scale ty)))
                                   (<= (+ x w) (1+ (* scale (+ tx tw))))
                                   (<= (+ y h) (1+ (* scale (+ ty th))))))
                            (plist-get layout :tiles))))))))

(ert-deftest me-day-draw-queue-holds-five-with-agents ()
  "The lanes get lower before the queue loses a row, at every size."
  (dolist (size me-day-draw-tests--sizes)
    (let ((titles (mapcar (lambda (a) (nth 5 a))
                          (me-day-draw-tests--areas me/day-sample (car size) (cdr size))))
          (xml (me-day-draw-tests--xml me/day-sample (car size) (cdr size))))
      (dolist (task (plist-get me/day-sample :queue))
        (should (member (plist-get task :title) titles))
        (should (string-match-p (concat ">" (plist-get task :reason) "<") xml))))))

(ert-deftest me-day-draw-queue-title-is-whole ()
  (let* ((title "Alterar o painel para ler outros produtos físicos da empresa")
         (data (me-day-draw-tests--with
                :queue (list (list :title title :project "p" :reason "marco venceu há 48 dias")))))
    (should (= 60 (length title)))
    (dolist (size '((3840 . 2064) (1900 . 2064)))
      (should (string-match-p (concat ">" title "<")
                              (me-day-draw-tests--xml data (car size) (cdr size)))))))

(defun me-day-draw-tests--plain (node)
  "Return the text of the SVG NODE, the numeric entities decoded."
  (replace-regexp-in-string "&#\\([0-9]+\\);"
                            (lambda (entity)
                              (string (string-to-number (substring entity 2 -1))))
                            (string-trim (dom-text node)) t t))

(defun me-day-draw-tests--text-y (data width height text)
  "Return the baseline of TEXT in the drawing of DATA at WIDTH and HEIGHT."
  (when-let* ((node (seq-find (lambda (node) (equal (me-day-draw-tests--plain node) text))
                              (dom-by-tag (car (me/day-draw data width height (me/day-colors))) 'text))))
    (dom-attr node 'y)))

(ert-deftest me-day-draw-long-title-takes-two-lines ()
  (let* ((title "Responder chamado seguro saúde com nova requisição")
         (data (me-day-draw-tests--with
                :minute 860 :events nil
                :queue (list (list :title title :project "casa" :reason "agendada para ontem"))))
         (size '(3840 . 2064))
         (first (me-day-draw-tests--text-y data (car size) (cdr size)
                                           "Responder chamado seguro saúde com nova"))
         (second (me-day-draw-tests--text-y data (car size) (cdr size) "requisição"))
         (reason (me-day-draw-tests--text-y data (car size) (cdr size) "casa · agendada para ontem")))
    (should (= 50 (length title)))
    (should (and first second reason))
    (should (< first second))
    (should (>= (- reason second) 60))
    (should (< reason (- me/day--base 104)))))

(ert-deftest me-day-draw-delivery-detail-is-on-the-bar-line ()
  (let ((title (me-day-draw-tests--text-y me/day-sample 3840 2064 "6 dias · em risco · fim em 02/01"))
        (name (seq-filter (lambda (node) (equal (me-day-draw-tests--plain node) "Checkout novo"))
                          (dom-by-tag (car (me/day-draw me/day-sample 3840 2064 (me/day-colors))) 'text))))
    (should (> title (dom-attr (car name) 'y)))))

(ert-deftest me-day-draw-two-deliveries-on-a-4k-screen-with-agents ()
  (let ((titles (mapcar (lambda (a) (nth 5 a))
                        (me-day-draw-tests--areas me/day-sample 3840 2064))))
    (should (member "Checkout novo" titles))
    (should (member "Relatórios 2.0" titles))))

(ert-deftest me-day-draw-sprint-keeps-the-heatmap ()
  (pcase-dolist (`(,data ,width ,height) (me-day-draw-tests--cases))
    (should (string-match-p "tarefas fechadas" (me-day-draw-tests--xml data width height)))
    ;; the 81 days up to today; the other rounded marks are the 10 wide bars of the needs
    (should (= 81 (seq-count (lambda (rect) (and (equal (dom-attr rect 'rx) 5)
                                                 (not (equal (dom-attr rect 'width) 10))))
                             (dom-by-tag (car (me/day-draw data width height (me/day-colors)))
                                         'rect))))))

;;; Focus

(defun me-day-draw-tests--stretch (title start end)
  "Return the clocked stretch of TITLE from START to END."
  (list :title title :project "p" :start start :end end :target nil))

(defun me-day-draw-tests--blocks (data)
  "Return the rectangles of the clocked stretches in the drawing of DATA."
  (seq-filter (lambda (rect) (equal (dom-attr rect 'rx) 10))
              (dom-by-tag (car (me/day-draw data 3840 2064 (me/day-colors))) 'rect)))

(ert-deftest me-day-draw-focus-blocks-end-by-the-present ()
  "Each block ends at or before the present; a short one has no text."
  (let* ((running (me-day-draw-tests--stretch "Rodando" 642 nil))
         (data (me-day-draw-tests--with
                :focus (list (me-day-draw-tests--stretch "Curta" 600 602) running)
                :clock running))
         (layout (me/day--layout data 3840 2064))
         (hours (plist-get layout :hours))
         (now (+ 330 (* (- 642 (* 60 (car hours)))
                        (/ (- (plist-get layout :vw) me/day--margin 330)
                           (float (* 60 (- (cdr hours) (car hours))))))))
         (blocks (me-day-draw-tests--blocks data)))
    (should (= 2 (length blocks)))
    (dolist (block blocks)
      (should (>= (dom-attr block 'width) 6))
      (should (<= (+ (dom-attr block 'x) (dom-attr block 'width)) (1+ now))))
    (should (equal (mapcar (lambda (b) (dom-attr b 'fill-opacity)) blocks) '(0.55 nil)))
    (should-not (string-match-p ">Curta<" (me-day-draw-tests--xml
                                           (me-day-draw-tests--with
                                            :focus (list (me-day-draw-tests--stretch "Curta" 600 602))))))))

(ert-deftest me-day-draw-focus-total ()
  "Beside the count of closed tasks; only the part that is not zero."
  (let ((focus (list (me-day-draw-tests--stretch "a" 480 570)
                     (me-day-draw-tests--stretch "b" 602 nil))))
    (should (string-match-p ">3 concluídas hoje · 2 h 10 de foco<"
                            (me-day-draw-tests--xml (me-day-draw-tests--with :focus focus))))
    (should (string-match-p ">2 h 10 de foco<"
                            (me-day-draw-tests--xml
                             (me-day-draw-tests--with :focus focus :closed nil))))
    (should (string-match-p ">3 concluídas hoje<"
                            (me-day-draw-tests--xml (me-day-draw-tests--with :focus nil)))))
  (should (equal (me/day--focus-time 48) "48 min"))
  (should (equal (me/day--focus-time 120) "2 h"))
  (should (equal (me/day--focus-time 125) "2 h 05")))

(ert-deftest me-day-draw-running-clock-is-the-current-item ()
  "After the event in progress and before the queue."
  (let* ((running (me-day-draw-tests--stretch "Rodando" 617 nil))
         (data (me-day-draw-tests--with :focus (list running) :clock running))
         (xml (me-day-draw-tests--xml data)))
    (should (eq (car (me/day--current data)) 'clock))
    (should (string-match-p ">Em foco<" xml))
    (should (string-match-p ">p · há 25 min<" xml))
    (should-not (string-match-p "termina em" xml))
    (let ((data (plist-put (copy-sequence data) :minute 860)))
      (should (eq (car (me/day--current data)) 'event))
      (should-not (string-match-p ">Em foco<" (me-day-draw-tests--xml data)))
      (should (= 1 (length (me-day-draw-tests--blocks data)))))))

(ert-deftest me-day-draw-early-stretch-widens-the-hours ()
  (should (equal (me/day--hours (me-day-draw-tests--with
                                 :focus (list (me-day-draw-tests--stretch "a" 390 420))))
                 '(6 . 19))))

(ert-deftest me-day-draw-twelve-stretches-have-their-areas ()
  "Every area of a full day has a key."
  (let* ((data (me-day-draw-tests--with
                :focus (mapcar (lambda (i)
                                 (me-day-draw-tests--stretch (format "s%d" i) (+ 480 (* 13 i))
                                                             (+ 490 (* 13 i))))
                               (number-sequence 0 11))
                :closed (mapcar (lambda (i) (list :title (format "c%d" i) :minute (+ 480 (* 15 i))))
                                (number-sequence 0 9))))
         (areas (me-day-draw-tests--areas data 3840 2064)))
    (dotimes (i 12)
      (should (member (format "s%d" i) (mapcar (lambda (a) (nth 5 a)) areas))))
    (should (< (length areas) me/day-area-limit))))

(ert-deftest me-day-draw-without-focus-is-as-before ()
  (let ((bare (copy-sequence me/day-sample)))
    (cl-remf bare :focus)
    (should (equal (me-day-draw-tests--xml (me-day-draw-tests--with :focus nil))
                   (me-day-draw-tests--xml bare)))
    (should-not (string-match-p "de foco" (me-day-draw-tests--xml bare)))
    (should-not (me-day-draw-tests--blocks bare))))

;;; Balance and forecast

(ert-deftest me-day-draw-balance-text ()
  (should (equal (me/day--balance-text '(:from "2026-12-07" :before 143 :open 138))
                 "saldo -5 desde 07/12"))
  (should (equal (me/day--balance-text '(:from "2026-12-07" :before 137 :open 138))
                 "saldo +1 desde 07/12"))
  (should-not (me/day--balance-text nil)))

(ert-deftest me-day-draw-balance-in-the-sprint-tile ()
  "Under the count, or at its place; inside the tile and left of the heatmap."
  (pcase-dolist (`(,data ,width ,height) (me-day-draw-tests--cases))
    (dolist (sprint (list (plist-get data :sprint) nil))
      (let* ((data (plist-put (copy-sequence data) :sprint sprint))
             (layout (me/day--layout data width height))
             (svg (car (me/day-draw data width height (me/day-colors))))
             (y (me-day-draw-tests--text-y data width height "saldo -5 desde 07/12"))
             (left (apply #'min (mapcar (lambda (rect) (dom-attr rect 'x))
                                        (seq-filter (lambda (rect)
                                                      (and (equal (dom-attr rect 'rx) 5)
                                                           (not (equal (dom-attr rect 'width) 10))))
                                                    (dom-by-tag svg 'rect))))))
        (pcase-let ((`(,x ,top ,_ ,h) (nth 3 (plist-get layout :tiles))))
          (should y)
          (should (< top y (+ top h)))
          (should (< (+ x 44 (* 20 32 0.52)) left))))))
  (should-not (string-match-p "saldo" (me-day-draw-tests--xml (me-day-draw-tests--with :balance nil)))))

(ert-deftest me-day-draw-longest-detail-leaves-a-bar ()
  (dolist (size '((3840 . 2064) (1280 . 1380))) ;. wide and narrow
    (let* ((data (me-day-draw-tests--with
                  :milestones '((:title "a" :done 1 :total 2 :level late
                                 :detail "atrasado há 120 dias · fim em mais de 1 ano"))))
           (svg (car (me/day-draw data (car size) (cdr size) (me/day-colors))))
           (bar (seq-find (lambda (rect) (and (equal (dom-attr rect 'height) 16)
                                              (equal (dom-attr rect 'rx) 8)))
                          (dom-by-tag svg 'rect))))
      (should (>= (dom-attr bar 'width) 200)))))

(provide 'me-day-draw-tests)
;;; me-day-draw-tests.el ends here
