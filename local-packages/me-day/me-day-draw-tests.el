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
    (should (equal (plist-get colors :focus) "#d97f00"))))

(ert-deftest me-day-draw-fit ()
  (should (equal (me/day--fit "curto" 40 1000) "curto"))
  (let ((cut (me/day--fit "um título bem comprido demais" 40 200)))
    (should (string-suffix-p "…" cut))
    (should (<= (length cut) (floor 200 (* 40 0.52)))))
  (should (<= (length (me/day--fit "abcdef" 40 100 t)) (floor 100 (* 40 0.6))))
  (should (equal (me/day--fit "abcdef" 40 5) "")))

;;; Layout and timeline

(defconst me-day-draw-tests--sizes '((3840 . 2064) (2560 . 1380) (2560 . 1010) (1280 . 1380)))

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
      (should (< (+ (plist-get layout :marks-y) 30) (plist-get layout :tiles-top))))))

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
                          (* (plist-get layout :tiles-top) (/ (car size) (plist-get layout :vw)))))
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

(ert-deftest me-day-draw-at-most-forty-areas ()
  (let ((events (mapcar (lambda (i) (list :title (format "e%d" i) :start (+ 480 (* 10 i)) :end (+ 490 (* 10 i))))
                        (number-sequence 0 59))))
    (should (= 40 (length (me-day-draw-tests--areas (me-day-draw-tests--with :events events) 3840 2064))))))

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

(provide 'me-day-draw-tests)
;;; me-day-draw-tests.el ends here
