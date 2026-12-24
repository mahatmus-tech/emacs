;;; me-board.el --- A task board and HTML pages for task files -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.6") (magit-section "3.3"))
;; Keywords: outlines, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is part of the me-dashboard package and has the same licence,
;; GPL-3.0-or-later: see the notice in me-dashboard.el.

;;; Commentary:

;; The second view of the me-dashboard package: a read-only board of the
;; work tasks, grouped by TODO keyword.  It reuses the sprint, the colours,
;; the faces and the section buffer of the dashboard (`v b' there opens
;; the board, `v d' here goes back).  Two forms fed by one model
;; (`me/board-cards'):
;;
;;   - `me/board': a section buffer with one lane per keyword and, inside
;;     it, one group per project; filtered with keys, folded with TAB;
;;   - `me/board-export': one HTML page with one column per keyword and
;;     the same filters as controls, opened in the browser.
;;
;; `me/task-html' exports the task file of the heading at point to an HTML
;; page and opens it.  The cards of the HTML board link to these pages.
;;
;; A card is a heading with a TODO keyword in an agenda file that has a
;; "#+PROPERTY: TASK_PROFILE" line, or in the archive file of one.  The
;; filters are the sprint, the keyword, a tag, a period and a text.
;;
;; The pages go to `me/board-directory', outside the Org tree.  The package
;; expects the host configuration to define `me/org-file'; the sprint
;; filter needs `me/org-sprint-start' (see custom.el).

;;; Code:

(require 'org)
(require 'ox-html)
(require 'calendar)
(require 'xml)
(require 'subr-x)
(require 'magit-section)
(require 'transient)
(require 'me-panel)
(require 'me-dashboard)
(require 'me-meeting)

(declare-function me/org-file "custom" (relative))

(defvar me/board-directory (locate-user-emacs-file "var/board/") ;> where the HTML pages go; outside the Org tree, so nothing generated is versioned
  "Directory of the exported board and task pages.
The board is board.html; a task page is tasks/<path of the task file>.html.")

(defvar me/board-html-theme "default" ;> the #+HTML_THEME of the board page
  "Name of the HTML export theme of the board page.")

(defvar me/board-task-html-themes nil ;> TASK_PROFILE -> #+HTML_THEME of the task pages; a profile not listed uses "default"
  "Alist from a company (TASK_PROFILE) to the HTML theme of its task pages.")

(defvar me/board-hidden-tags '("agenda") ;> tags every card has; not worth a filter
  "Tags left out of the cards.")

;;; Model

(defun me/board--sprint-first ()
  "Return the day number of the first day of the current sprint, or nil.
Sprints have 14 days and are counted from `me/org-sprint-start'."
  (when me/org-sprint-start
    (let ((anchor (me/dashboard--day-number me/org-sprint-start)))
      (+ anchor (* 14 (floor (- (me/dashboard--day-number (me/dashboard--today)) anchor)
                             14))))))

(defun me/board--sprint-range (offset)
  "Return (FIRST . LAST) days of the sprint OFFSET sprints from the current one.
Offset 0 is the sprint of the dashboard; a negative offset is an older
sprint, also before `me/org-sprint-start'.  Return nil when no sprint is
set."
  (when-let* ((first (me/board--sprint-first))
              (start (+ first (* 14 offset))))
    (cons (me/dashboard--day-string start) (me/dashboard--day-string (+ start 13)))))

(defun me/board--title (card)
  "Return the title of CARD without the team's ID at its start."
  (let ((title (plist-get card :title))
        (ref (plist-get card :ref)))
    (if (and ref (string-prefix-p ref title))
        (replace-regexp-in-string "\\`[ \t:-]+" "" (substring title (length ref)))
      title)))

(defun me/board--local-tags (card)
  "Return the tags of CARD that its whole agenda file does not share."
  (seq-difference (plist-get card :tags) (plist-get card :file-tags)))

(defun me/board--day (stamp)
  "Return the day of the Org timestamp STAMP as YYYY-MM-DD, or nil."
  (and stamp (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" stamp)
       (match-string 0 stamp)))

(defun me/board--card ()
  "Return the card of the heading at point, or nil when it has no keyword."
  (when-let* ((state (org-get-todo-state)))
    (let* ((done (and (member state org-done-keywords) t))
           (closed (me/board--day (org-entry-get nil "CLOSED")))
           (deadline (me/board--day (org-entry-get nil "DEADLINE")))
           (scheduled (me/board--day (org-entry-get nil "SCHEDULED")))
           (tags (seq-uniq (append (mapcar #'substring-no-properties (org-get-tags))
                                   (split-string (or (org-entry-get nil "ARCHIVE_ITAGS") "") " " t)))))
      (list :state (substring-no-properties state)
            :done done
            :title (org-get-heading t t t t)
            :ref (org-entry-get nil "TASK_REF")
            :url (org-entry-get nil "TASK_URL")
            :mr (org-entry-get nil "TASK_MR")
            :task-file (org-entry-get nil "TASK_FILE")
            :tags (seq-difference tags me/board-hidden-tags)
            :deadline deadline
            :date (if done closed (or deadline scheduled))
            :pos (point)))))

(defun me/board--file-keyword (name)
  "Return the value of the keyword that matches the regexp NAME in the buffer."
  (goto-char (point-min))
  (let ((case-fold-search t))
    (and (re-search-forward (format "^#\\+%s:?[ \t]+\\(.+\\)" name) nil t)
         (string-trim (match-string 1)))))

(defun me/board--category-label (file)
  "Return the label the dashboard gives to the agenda FILE, or nil."
  (when (fboundp 'me/org-agenda--categories)
    (nth 1 (seq-find (lambda (category) (file-equal-p (me/org-file (nth 2 category)) file))
                     (me/org-agenda--categories)))))

(defun me/board-cards ()
  "Return the cards of every work agenda file and of its archive file.
A card also carries the project of its file (the file title up to a
colon), the company and the tags of the whole file, and the :scope of its
heading.  Cards out of the active `me/panel-scope' are left out."
  (let (cards)
    (dolist (file (me/daily--profile-files))
      (let ((head (with-temp-buffer
                    (insert-file-contents file nil 0 4000)
                    (list :profile (me/board--file-keyword "PROPERTY:[ \t]+TASK_PROFILE")
                          :project (or (me/board--category-label file)
                                       (string-trim (car (split-string (or (me/board--file-keyword "TITLE")
                                                                           (file-name-base file))
                                                                       ":"))))
                          :file-tags (split-string (or (me/board--file-keyword "FILETAGS") "") ":" t)))))
        (dolist (source (list file (concat file "_archive")))
          (when (file-exists-p source)
            (me/daily--map-file
             source
             (lambda ()
               (when-let* ((card (me/board--card))
                           (scope (me/panel-scope-of-heading (plist-get head :profile))) ;. the archive has no #+PROPERTY line: the one of FILE
                           ((me/panel-scope-p scope))) ;. here, before any filter: sprints, tags and counts are of these cards
                 (push (append (list :file source :scope scope) head card) cards))))))))
    (nreverse cards)))

(defun me/board--sprint-of (card)
  "Return the sprint offset of CARD: 0 current, -1 the one before, and so on.
An open card is in the current sprint; a closed card is in the sprint of
its closing day.  Return nil without a sprint or without a closing day."
  (when-let* ((first (me/board--sprint-first)))
    (if (not (plist-get card :done))
        0
      (when-let* ((date (plist-get card :date)))
        (floor (- (me/dashboard--day-number date) first) 14)))))

(defun me/board--sprints (cards)
  "Return the sprint offsets that have a card in CARDS, newest first.
The current sprint, 0, is always in the list."
  (sort (seq-uniq (cons 0 (delq nil (mapcar #'me/board--sprint-of cards)))) #'>))

(defun me/board--match-p (card filters)
  "Return non-nil when CARD passes FILTERS.
FILTERS is a plist with the optional keys :sprint (an offset), :state,
:tag, :from, :to (days as YYYY-MM-DD) and :text.  The period compares the
closing day of a closed card and the deadline or schedule of an open one;
a card without that day does not pass a period."
  (let ((sprint (plist-get filters :sprint))
        (state (plist-get filters :state))
        (tag (plist-get filters :tag))
        (from (plist-get filters :from))
        (to (plist-get filters :to))
        (text (plist-get filters :text))
        (date (plist-get card :date)))
    (and (or (null sprint) (eql sprint (me/board--sprint-of card)))
         (or (null state) (equal state (plist-get card :state)))
         (or (null tag) (member tag (plist-get card :tags)))
         (or (and (null from) (null to))
             (and date
                  (or (null from) (not (string< date from)))
                  (or (null to) (not (string< to date)))))
         (or (null text)
             (string-match-p (regexp-quote (downcase text))
                             (downcase (concat (plist-get card :ref) " " (plist-get card :title))))))))

(defun me/board--keywords ()
  "Return the keywords of `org-todo-keywords', in order, without their keys."
  (seq-mapcat (lambda (sequence)
                (mapcar (lambda (keyword) (replace-regexp-in-string "(.*\\'" "" keyword))
                        (remove "|" (cdr sequence))))
              org-todo-keywords))

(defun me/board--lanes (cards)
  "Group CARDS by keyword; return an alist in the order of the keywords."
  (mapcar (lambda (state)
            (cons state (seq-filter (lambda (card) (equal state (plist-get card :state))) cards)))
          (seq-uniq (append (me/board--keywords)
                            (mapcar (lambda (card) (plist-get card :state)) cards)))))

;;; Task pages

(defun me/board--task-page-name (task-file) ;> keeps the folders of TASK-FILE: two subjects can hold files of one name
  "Return the page of TASK-FILE, relative to `me/board-directory'.
TASK-FILE is relative to the Org root."
  (concat "tasks/" (file-name-sans-extension task-file) ".html"))

(defun me/board--task-page (task-file)
  "Return the path of the HTML page of TASK-FILE.
TASK-FILE is relative to the Org root."
  (expand-file-name (me/board--task-page-name task-file) me/board-directory))

(defun me/board--export-task (task-file profile)
  "Export TASK-FILE of the company PROFILE to its HTML page; return the page.
TASK-FILE is relative to the Org root.  The summary table is refreshed in
the export only: the task file is not changed."
  (let ((source (me/org-file task-file))
        (page (me/board--task-page task-file)))
    (unless (file-exists-p source)
      (user-error "TASK_FILE aponta para um arquivo que não existe: %s" source))
    (make-directory (file-name-directory page) t)
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-max))
      (insert "\n#+HTML_THEME: " (or (cdr (assoc profile me/board-task-html-themes)) "default")
              "\n#+OPTIONS: toc:nil num:nil\n")
      (setq default-directory (file-name-directory source))
      (let ((org-inhibit-startup t))
        (delay-mode-hooks (org-mode)))
      (ignore-errors (org-update-all-dblocks))
      (let ((org-export-with-broken-links 'mark))
        (org-export-to-file 'html page)))
    page))

;;;###autoload
(defun me/task-html ()
  "Export the task file of the task at point to HTML and open the page.
Work on a task heading, on a task line of an agenda buffer and inside a
task file."
  (interactive)
  (let* ((marker (cond ((derived-mode-p 'org-agenda-mode)
                        (or (org-get-at-bol 'org-hd-marker)
                            (user-error "Nenhuma task nesta linha")))
                       ((derived-mode-p 'org-mode) (point-marker))
                       (t (user-error "Não é um buffer Org nem de agenda"))))
         (task (org-with-point-at marker
                 (if-let* ((source (org-entry-get (point-min) "TASK_SOURCE"))
                           (found (org-id-find source t)))
                     found
                   (org-back-to-heading t)
                   (point-marker))))
         (page (org-with-point-at task
                 (me/board--export-task
                  (or (org-entry-get nil "TASK_FILE")
                      (user-error "Este heading não tem arquivo de task"))
                  (org-entry-get nil "TASK_PROFILE" t)))))
    (browse-url (concat "file://" page))
    page))

;;; HTML board

(defvar me/board-state-colors ;> lane colours of the HTML board, from the dashboard palette; a keyword not listed is grey
  `(("TODO" . "#8b93a7") ;. neutral: nothing about it asks for you
    ("NEXT" . ,(alist-get 'plan me/panel-colors))
    ("WAIT" . ,(alist-get 'wait me/panel-colors))
    ("DONE" . ,(alist-get 'done me/panel-colors)))
  "Alist from TODO keyword to the colour of its lane in the HTML board.")

(defconst me/board-html-style ;> scoped under .me-board so it coexists with the export theme; text colours inherit from the theme
  (format
   ".me-board{--line:#8883;--soft:#8881;--late:%s;width:calc(100vw - 3rem);position:relative;left:50%%;transform:translateX(-50%%);box-sizing:border-box}
.me-board [hidden]{display:none!important}
.me-board .mb-filter{display:flex;flex-wrap:wrap;gap:.5rem .9rem;align-items:center;margin:0 0 1rem;padding:.6rem .8rem;border:1px solid var(--line);border-radius:10px;background:var(--soft);font-size:.85em}
.me-board .mb-filter label{white-space:nowrap;display:inline-flex;align-items:center;gap:.35rem}
.me-board .mb-filter select,.me-board .mb-filter input[type=date],.me-board .mb-filter input[type=search]{font:inherit;color:inherit;background:transparent;border:1px solid var(--line);border-radius:6px;padding:.2rem .45rem;color-scheme:light dark}
.me-board .mb-filter option{color:#111;background:#fff}
.me-board .mb-filter button{font:inherit;color:inherit;background:transparent;border:1px solid var(--line);border-radius:6px;padding:.1rem .55rem;cursor:pointer;margin-left:-.5rem}
.me-board .mb-filter input[type=search]{min-width:16rem;flex:1}
.me-board .mb-chip{border:1px solid var(--c);border-radius:999px;padding:.1rem .6rem;cursor:pointer;opacity:.45;font-weight:600;letter-spacing:.03em}
.me-board .mb-chip:has(input:checked){opacity:1;background:color-mix(in srgb,var(--c) 18%%,transparent)}
.me-board .mb-chip input{display:none}
.me-board .mb-lanes{display:flex;gap:.75rem;align-items:flex-start}
.me-board .mb-lane{flex:1 1 0;min-width:0;border:1px solid var(--line);border-top:3px solid var(--c);background:var(--soft);border-radius:10px;padding:.5rem}
.me-board .mb-lane.mb-empty{flex:0 0 7rem;opacity:.55}
.me-board .mb-lane h3{margin:.15rem .25rem .6rem;font-size:.8em;letter-spacing:.08em;display:flex;justify-content:space-between;color:var(--c)}
.me-board .mb-count{opacity:.8}
.me-board .mb-card{border:1px solid var(--line);border-left:3px solid var(--c);border-radius:8px;padding:.5rem .6rem;margin-bottom:.45rem;font-size:.84em;line-height:1.35;background:var(--soft)}
.me-board .mb-card:hover{border-color:var(--c)}
.me-board .mb-card a{text-decoration:none;color:inherit}
.me-board .mb-card a:hover{text-decoration:underline}
.me-board .mb-top{display:flex;justify-content:space-between;gap:.5rem;font-size:.85em;margin-bottom:.25rem;opacity:.75}
.me-board .mb-ref{font-weight:700;color:var(--c);opacity:1}
.me-board .mb-title{font-weight:500}
.me-board .mb-done .mb-title{opacity:.6}
.me-board .mb-meta{display:flex;flex-wrap:wrap;gap:.3rem;margin-top:.4rem;font-size:.8em;opacity:.85}
.me-board .mb-meta:empty{display:none}
.me-board .mb-tag,.me-board .mb-mr,.me-board .mb-when{border:1px solid var(--line);border-radius:999px;padding:0 .45rem;white-space:nowrap}
.me-board .mb-late{color:var(--late);border-color:var(--late);font-weight:600}
@media(max-width:900px){.me-board .mb-lanes{flex-direction:column}.me-board .mb-lane,.me-board .mb-lane.mb-empty{flex:1 1 auto;width:100%%}}"
   (alist-get 'late me/panel-colors))
  "CSS of the board, scoped under the me-board class.")

(defconst me/board-html-script ;> filters the cards in the page; no network, no library
  "(function(){var r=document.currentScript.parentNode,q=function(s){return r.querySelector(s)};
function run(){var sp=q('.mb-sprint').value,tg=q('.mb-tagsel').value,fr=q('.mb-from').value,to=q('.mb-to').value,
tx=q('.mb-text').value.toLowerCase(),st={};
r.querySelectorAll('.mb-state').forEach(function(b){st[b.value]=b.checked});
r.querySelectorAll('.mb-lane').forEach(function(l){var n=0;l.hidden=!st[l.dataset.state];
l.querySelectorAll('.mb-card').forEach(function(c){var d=c.dataset.date,
ok=(sp===''||c.dataset.sprint===sp)&&(tg===''||(' '+c.dataset.tags+' ').indexOf(' '+tg+' ')>=0)
&&((fr===''&&to==='')||(d!==''&&(fr===''||d>=fr)&&(to===''||d<=to)))
&&(tx===''||c.textContent.toLowerCase().indexOf(tx)>=0);
c.hidden=!ok;if(ok)n++});l.querySelector('.mb-count').textContent=n;l.classList.toggle('mb-empty',n===0)})}
r.querySelectorAll('.mb-filter input,.mb-filter select').forEach(function(e){e.addEventListener('input',run)});
function step(n){var s=q('.mb-sprint'),i=s.selectedIndex+n;if(i>=0&&i<s.options.length-1){s.selectedIndex=i;run()}}
[['.mb-prev',1],['.mb-next',-1]].forEach(function(b){var e=q(b[0]);if(e)e.addEventListener('click',function(){step(b[1])})});
run()})();"
  "JavaScript of the board filters.")

(defun me/board--when (card)
  "Return (TEXT . LATE) for the day of CARD, or nil when it has none.
TEXT is the closing day of a closed card; for an open card, the day and
how far it is.  LATE is non-nil when an open card is past its day."
  (when-let* ((left (and (plist-get card :date) (me/dashboard--days-left (plist-get card :date)))))
    (let ((day (substring (plist-get card :date) 5)))
      (cond ((plist-get card :done) (cons day nil))
            ((< left 0) (cons (format "%s · %dd atrasada" day (- left)) t))
            ((= left 0) (cons (format "%s · hoje" day) nil))
            (t (cons (format "%s · em %dd" day left) nil))))))

(defun me/board--color (state)
  "Return the lane colour of the keyword STATE."
  (or (cdr (assoc state me/board-state-colors)) "#8b93a7"))

(defun me/board--html-card (card)
  "Return the HTML of CARD.
The title links the task page when the card has a task file."
  (let* ((task-file (plist-get card :task-file))
         (title (me/dashboard--esc (me/board--title card)))
         (sprint (me/board--sprint-of card))
         (day (me/board--when card)))
    (concat
     (format "<div class=\"mb-card%s\" data-sprint=\"%s\" data-tags=\"%s\" data-date=\"%s\">"
             (if (plist-get card :done) " mb-done" "")
             (if sprint (number-to-string sprint) "")
             (me/dashboard--esc (string-join (plist-get card :tags) " "))
             (or (plist-get card :date) ""))
     "<div class=\"mb-top\"><span class=\"mb-ref\">"
     (if-let* ((ref (plist-get card :ref)))
         (if (plist-get card :url)
             (format "<a href=\"%s\">%s</a>" (me/dashboard--esc (plist-get card :url)) (me/dashboard--esc ref))
           (me/dashboard--esc ref))
       "")
     "</span><span class=\"mb-project\">" (me/dashboard--esc (plist-get card :project)) "</span></div>"
     "<div class=\"mb-title\">"
     (if task-file
         (format "<a href=\"%s\">%s</a>"
                 (mapconcat #'url-hexify-string (split-string (me/board--task-page-name task-file) "/") "/")
                 title)
       title)
     "</div><div class=\"mb-meta\">"
     (if day
         (format "<span class=\"mb-when%s\">%s</span>" (if (cdr day) " mb-late" "") (car day))
       "")
     (mapconcat (lambda (url) (format "<a class=\"mb-mr\" href=\"%s\">MR</a>" (me/dashboard--esc url)))
                (split-string (or (plist-get card :mr) "") " " t) "")
     (mapconcat (lambda (tag) (format "<span class=\"mb-tag\">%s</span>" (me/dashboard--esc tag)))
                (me/board--local-tags card) "")
     "</div></div>")))

(defun me/board--html (cards)
  "Return the HTML block of the board of CARDS: filters, lanes and script."
  (let ((lanes (me/board--lanes cards))
        (tags (sort (seq-uniq (seq-mapcat (lambda (card) (plist-get card :tags)) cards)) #'string<))
        (sprint (me/board--sprint-range 0)))
    (concat
     "<div class=\"me-board\">\n<style>" me/board-html-style "</style>\n<div class=\"mb-filter\">"
     "<label>Sprint <select class=\"mb-sprint\">"
     (if sprint
         (mapconcat (lambda (offset)
                      (let ((range (me/board--sprint-range offset)))
                        (format "<option value=\"%d\"%s>%s%s a %s</option>" offset
                                (if (= offset 0) " selected" "")
                                (if (= offset 0) "atual: " "")
                                (car range) (cdr range))))
                    (me/board--sprints cards) "")
       "")
     "<option value=\"\">todas</option></select></label>"
     (if sprint
         (concat "<button type=\"button\" class=\"mb-prev\" title=\"sprint anterior\">‹</button>"
                 "<button type=\"button\" class=\"mb-next\" title=\"sprint seguinte\">›</button>")
       "")
     (mapconcat (lambda (lane)
                  (format "<label class=\"mb-chip\" style=\"--c:%s\"><input type=\"checkbox\" class=\"mb-state\" value=\"%s\" checked>%s</label>"
                          (me/board--color (car lane)) (car lane) (car lane)))
                lanes "")
     "<label>Tag <select class=\"mb-tagsel\"><option value=\"\">todas</option>"
     (mapconcat (lambda (tag) (format "<option>%s</option>" (me/dashboard--esc tag))) tags "")
     "</select></label>"
     "<label>De <input type=\"date\" class=\"mb-from\"></label>"
     "<label>Até <input type=\"date\" class=\"mb-to\"></label>"
     "<input type=\"search\" class=\"mb-text\" placeholder=\"texto ou ID\">"
     "</div>\n<div class=\"mb-lanes\">\n"
     (mapconcat (lambda (lane)
                  (format "<div class=\"mb-lane\" data-state=\"%s\" style=\"--c:%s\"><h3>%s <span class=\"mb-count\">%d</span></h3>%s</div>\n"
                          (car lane) (me/board--color (car lane)) (car lane) (length (cdr lane))
                          (mapconcat #'me/board--html-card (cdr lane) "\n")))
                lanes "")
     "</div>\n<script>" me/board-html-script "</script>\n</div>")))

;;;###autoload
(defun me/board-export ()
  "Export the board and the page of every task that has a task file.
Write board.html and the pages under tasks/ under `me/board-directory', open the
board in the browser and return its path."
  (interactive)
  (let ((cards (me/board-cards))
        (page (expand-file-name "board.html" me/board-directory)))
    (make-directory me/board-directory t)
    ;; ponytail: every task page is exported on every run, about half a
    ;; second each; compare modification times when the count makes it slow.
    (dolist (card cards)
      (when-let* ((task-file (plist-get card :task-file)))
        (when (file-exists-p (me/org-file task-file))
          (me/board--export-task task-file (plist-get card :profile)))))
    (with-temp-buffer
      (insert "#+TITLE: Quadro de tasks"
              (if me/panel-scope (format " (escopo: %s)" me/panel-scope) "") ;. the page says it is not the whole of the work
              "\n#+HTML_THEME: " me/board-html-theme
              "\n#+OPTIONS: toc:nil num:nil\n\nGerado em "
              (format-time-string "%Y-%m-%d %H:%M") ".\n\n#+begin_export html\n"
              (me/board--html cards) "\n#+end_export\n")
      (let ((org-inhibit-startup t))
        (delay-mode-hooks (org-mode)))
      (org-export-to-file 'html page))
    (browse-url (concat "file://" page))
    page))

;;; Buffer board

(defvar-local me/board--filters nil
  "The filters of this board buffer, a plist for `me/board--match-p'.")

(defun me/board--face (text face)
  "Return TEXT in FACE.
Set `font-lock-face' too: font-lock refontifies a section buffer from it."
  (propertize text 'face face 'font-lock-face face))

(defvar me/board-state-icons ;> Nerd Font character of a lane, by its TODO keyword; a keyword not listed has none
  '(("INBOX" . ?\U000f0687) ;. nf-md-inbox
    ("TODO" . ?\U000f0130) ;. nf-md-checkbox_blank_circle_outline
    ("NEXT" . ?\U000f0ce0) ;. nf-md-arrow_right_circle_outline
    ("WAIT" . ?\U000f051f) ;. nf-md-timer_sand
    ("DONE" . ?\U000f05e1) ;. nf-md-check_circle_outline
    ("CANCELED" . ?\U000f015a)) ;. nf-md-close_circle_outline
  "Icon of each lane of the board: an alist of (KEYWORD . CHARACTER).")

(defun me/board--marks (card)
  "Return the icons of what CARD has: a merge request, a ticket, a task file.
Each has its value as tooltip.  Empty where icons cannot be drawn."
  (mapconcat (lambda (mark)
               (if-let* ((value (plist-get card (car mark)))
                         (icon (me/panel-icon (cdr mark) 'shadow))
                         ((not (string-empty-p icon))))
                   (propertize icon 'help-echo value)
                 ""))
             `((:mr . ,(alist-get 'merge-request me/panel-type-icons))
               (:url . ?\U000f0339) ;. nf-md-link_variant
               (:task-file . ?\U000f09ee)) ;. nf-md-file_document_outline
             ""))

(defun me/board--column (cards width) ;> where the day starts: after the longest title, less when day, tags and icons need the room
  "Return the column of the day for CARDS in a window WIDTH columns wide.
It holds the longest title, and leaves room for the day, the longest tags
and the icons."
  (let ((longest 0) (tags 0))
    (dolist (card cards)
      (setq longest (max longest (string-width (me/board--title card)))
            tags (max tags (string-width (string-join (me/board--local-tags card) " ")))))
    (max 30 (min (+ longest 15) (- width 20 tags 8))))) ;. 15: indent, ID and gap; 20: the day; 8: the icons

(defun me/board--line (card column)
  "Return the buffer line of CARD, its day at COLUMN.
Columns: the team's ID, the title, the day, the tags, then an icon for
its merge request, its ticket and its task file (`me/board--marks').
The property `me-board-card' of the line holds the card."
  (let ((day (me/board--when card)))
    (propertize
     (concat "    "
             (me/board--face (format "%-9s" (or (plist-get card :ref) "·")) 'font-lock-constant-face)
             (me/board--face (me/panel-fit (me/board--title card) (- column 15))
                             (if (plist-get card :done) 'shadow 'default))
             (me/panel-align column)
             (if day (me/board--face (car day) (if (cdr day) 'error 'shadow)) "")
             (me/panel-align (+ column 20))
             (me/board--face (string-join (me/board--local-tags card) " ") 'font-lock-comment-face)
             (let ((marks (me/board--marks card)))
               (if (string-empty-p marks) "" (concat "  " marks)))
             "\n")
     'me-board-card card)))

(defun me/board--filters-text (filters)
  "Return the text of the header line that names the active FILTERS."
  (let ((active (seq-filter #'cdr
                            `(("sprint" . ,(pcase (plist-get filters :sprint)
                                             ('nil nil) (0 "atual") (-1 "anterior")
                                             (offset (number-to-string offset))))
                              ("estado" . ,(plist-get filters :state))
                              ("tag" . ,(plist-get filters :tag))
                              ("de" . ,(plist-get filters :from))
                              ("até" . ,(plist-get filters :to))
                              ("texto" . ,(plist-get filters :text))))))
    (concat "Filtros: "
            (if active
                (mapconcat (lambda (pair) (concat (car pair) "=" (cdr pair))) active "  ")
              "nenhum"))))

(defun me/board--insert (cards filters width)
  "Insert the board of the CARDS that pass FILTERS, for WIDTH columns.
One section per keyword; inside it, one section per project."
  (let* ((shown (seq-filter (lambda (card) (me/board--match-p card filters)) cards))
         (cancelled (seq-count (lambda (card) (equal (plist-get card :state) "CANCELED")) shown))
         (inbox (me/daily-inbox-count me/panel-scope)) ;. inbox.org has no cards, so the header says how many wait there
         (sprint (me/board--sprint-range (or (plist-get filters :sprint) 0)))
         (column (me/board--column shown width))
         (lanes (seq-filter (lambda (lane) (member (plist-get filters :state) (list nil (car lane))))
                            (me/board--lanes shown))))
    (me/panel-header ;. stays in place while the board scrolls
     (propertize "Board" 'face 'bold) "   " (format-time-string "%Y-%m-%d")
     (and sprint (plist-get filters :sprint)
          (format "   sprint %s → %s" (car sprint) (cdr sprint)))
     (format "   %d tasks · abertas %d · fechadas %d" (length shown)
             (seq-count (lambda (card) (not (plist-get card :done))) shown)
             (- (seq-count (lambda (card) (plist-get card :done)) shown) cancelled)) ;. dropped is not closed
     (and (> cancelled 0) (format " · canceladas %d" cancelled))
     (and (> inbox 0) (format " · %d no Inbox" inbox))
     "   "
     (me/board--filters-text filters))
    (magit-insert-section (board nil nil)
      (dolist (lane (seq-filter #'cdr lanes))
          (unless (bobp) (insert "\n"))
          (magit-insert-section (lane (car lane) nil)
            (magit-insert-heading
              (concat (me/board--face (concat (me/panel-icon (cdr (assoc (car lane) me/board-state-icons)))
                                              (car lane))
                                      'me/panel-section)
                      (me/board--face (format "  %d" (length (cdr lane))) 'shadow)))
            (dolist (group (seq-group-by (lambda (card) (plist-get card :project)) (cdr lane)))
              (magit-insert-section (project (concat (car lane) "|" (car group)) nil)
                (magit-insert-heading
                  (concat "  " (me/board--face (car group) 'me/panel-name)
                          (me/board--face (format "  %d" (length (cdr group))) 'shadow)))
                (dolist (card (cdr group))
                  (magit-insert-section (card (list (plist-get card :file) (plist-get card :pos)) nil)
                    (insert (me/board--line card column))))))))
      (when-let* ((empty (mapcar #'car (seq-remove #'cdr lanes)))) ;. no section: `n' and `p' skip it
        (unless (bobp) (insert "\n"))
        (insert (me/board--face (concat "vazios: " (string-join empty " · ")) 'shadow) "\n")))))

(defun me/board-refresh ()
  "Read the agenda files again and redraw the board.
Folded sections stay folded and point stays on its task, or on its line
number when a filter hid the task."
  (interactive)
  (let ((inhibit-read-only t))
    (me/panel-keeping-point
      (erase-buffer)
      (me/board--insert (me/board-cards) me/board--filters (me/panel-columns))))
  (me/panel-show-marks))

(defun me/board--set (key value)
  "Set the filter KEY to VALUE (an empty string clears it) and redraw."
  (setq me/board--filters
        (plist-put me/board--filters key (if (equal value "") nil value)))
  (me/board-refresh))

(defun me/board--sprint-choices (cards)
  "Return an alist (LABEL . OFFSET) of the sprints of CARDS, newest first.
A label has the days of the sprint and its number of cards.  The last
entry, \"todas\", has a nil offset."
  (append
   (mapcar (lambda (offset)
             (let ((range (me/board--sprint-range offset)))
               (cons (format "%s%s → %s · %d tasks" (if (= offset 0) "atual · " "")
                             (car range) (cdr range)
                             (seq-count (lambda (card) (eql offset (me/board--sprint-of card)))
                                        cards))
                     offset)))
           (me/board--sprints cards))
   '(("todas"))))

(defun me/board-filter-sprint ()
  "Pick the sprint to show from a list; an empty answer shows all."
  (interactive)
  (unless (me/board--sprint-first)
    (user-error "Defina `me/org-sprint-start' para filtrar por sprint"))
  (let* ((choices (me/board--sprint-choices (me/board-cards)))
         (answer (completing-read
                  "Sprint (vazio = todas): "
                  (lambda (string predicate action) ;. keep the list in sprint order
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action choices string predicate)))
                  nil t)))
    (me/board--set :sprint (cdr (assoc answer choices)))))

(defun me/board--sprint-step (older)
  "Show the nearest sprint with cards: an older one when OLDER, else a newer.
Without a sprint filter, start from the current sprint."
  (let* ((now (or (plist-get me/board--filters :sprint) 0))
         (sprints (me/board--sprints (me/board-cards)))
         (target (if older
                     (seq-find (lambda (offset) (< offset now)) sprints)
                   (seq-find (lambda (offset) (> offset now)) (reverse sprints)))))
    (unless target
      (user-error (if older "Não há sprint anterior com tasks" "Já é a sprint mais recente")))
    (me/board--set :sprint target)))

(defun me/board-sprint-previous ()
  "Show the nearest older sprint that has tasks."
  (interactive)
  (me/board--sprint-step t))

(defun me/board-sprint-next ()
  "Show the nearest newer sprint that has tasks, up to the current one."
  (interactive)
  (me/board--sprint-step nil))

(defun me/board-filter-state ()
  "Show one keyword; an empty answer shows all."
  (interactive)
  (me/board--set :state (completing-read "Estado (vazio = todos): " (me/board--keywords))))

(defun me/board-filter-tag ()
  "Show the cards with one tag; an empty answer shows all."
  (interactive)
  (me/board--set :tag (completing-read "Tag (vazio = todas): "
                                       (seq-uniq (seq-mapcat (lambda (card) (plist-get card :tags))
                                                             (me/board-cards))))))

(defun me/board--read-day (answer)
  "Return the day, \"YYYY-MM-DD\", that ANSWER names, or \"\" when it is empty.
ANSWER is read as Org reads a date: a whole date, 12-01, +1w, -3d.  A
date without its year or month is of this year or month, not the next:
a period looks back more often than ahead."
  (if (string-blank-p answer)
      ""
    (let ((org-read-date-prefer-future nil))
      (org-read-date nil nil answer))))

(defun me/board-filter-period ()
  "Ask for the first and the last day of the period.
Each answer is a date as Org reads one (`me/board--read-day'); an empty
answer leaves that side open."
  (interactive)
  (let ((from (me/board--read-day (read-string "De (data, +1w, -3d; vazio = sem limite): "
                                          (plist-get me/board--filters :from))))
        (to (me/board--read-day (read-string "Até (data, +1w, -3d; vazio = sem limite): "
                                        (plist-get me/board--filters :to)))))
    (setq me/board--filters (plist-put me/board--filters :from (if (equal from "") nil from)))
    (me/board--set :to to)))

(defun me/board-filter-text ()
  "Show the cards whose ID or title has a text; an empty answer shows all."
  (interactive)
  (me/board--set :text (read-string "Texto (vazio = todos): ")))

(defun me/board-filter-clear ()
  "Remove every filter."
  (interactive)
  (setq me/board--filters nil)
  (me/board-refresh))

(defun me/board--card-at-point ()
  "Return the card of the current line, or signal an error."
  (or (get-text-property (line-beginning-position) 'me-board-card)
      (user-error "Nenhuma task nesta linha")))

(defun me/board--tasks ()
  "Return the task of the card on this line, for the shared task keys.
The place is the agenda heading, never the task file."
  (when-let* ((card (get-text-property (line-beginning-position) 'me-board-card)))
    (list (cons (me/board--title card) (cons (plist-get card :file) (plist-get card :pos))))))

(defun me/board-visit ()
  "Show the task file of the card at point, or its heading when it has none."
  (interactive)
  (let ((card (me/board--card-at-point)))
    (if (and (plist-get card :task-file) (file-exists-p (me/org-file (plist-get card :task-file))))
        (pop-to-buffer (find-file-noselect (me/org-file (plist-get card :task-file)))) ;. `find-file' does not go through `display-buffer'
      (pop-to-buffer (find-file-noselect (plist-get card :file)))
      (goto-char (plist-get card :pos))
      (org-fold-show-context))))

(defun me/board-task-html ()
  "Export the task page of the card at point and open it in the browser."
  (interactive)
  (let ((card (me/board--card-at-point)))
    (browse-url (concat "file://"
                        (me/board--export-task
                         (or (plist-get card :task-file) (user-error "Esta task não tem arquivo"))
                         (plist-get card :profile))))))

(defvar me/board-mode-map
  (let ((map (make-sparse-keymap))) ;. the shared keys are those of `me/panel-mode-map'
    (define-key map "[" #'me/board-sprint-previous)
    (define-key map "]" #'me/board-sprint-next)
    map)
  "Keymap of `me/board-mode': the steps from sprint to sprint.")

(defun me/board--card-p ()
  "Return non-nil when the current line is a task."
  (get-text-property (line-beginning-position) 'me-board-card))

(transient-define-prefix me/board-filters ()
  "Filtros do board."
  [["Filtros"
    ("/" "texto" me/board-filter-text)
    ("k" "estado" me/board-filter-state)
    ("t" "tag" me/board-filter-tag)
    ("s" "sprint" me/board-filter-sprint)
    ("d" "período" me/board-filter-period)
    ("[" "sprint anterior" me/board-sprint-previous)
    ("]" "sprint seguinte" me/board-sprint-next)]])

(transient-define-prefix me/board-verbs ()
  "Comandos que só o board tem; os de uma task ficam apagados fora de uma."
  [["Board"
    ("h" "página HTML da task" me/board-task-html :inapt-if-not me/board--card-p)
    ("e" "exportar o board em HTML" me/board-export)]])

(define-derived-mode me/board-mode magit-section-mode "Board"
  "Major mode of the task board buffer.
TAB folds the section at point: a keyword or a project.  The keys are
those of every panel (`me/panel-mode').  Of its own it has the filters,
behind \\`/', the sprint steps \\`[' and \\`]', and the pages, behind \\`x'.
The totals and the active filters stay in the header line."
  (setq-local me/panel-visit-function #'me/board-visit
              me/panel-filter-menu 'me/board-filters
              me/panel-clear-function #'me/board-filter-clear
              me/panel-verb-menu 'me/board-verbs
              me/panel-task-function #'me/board--tasks
              me/panel-marks-function #'me/panel-show-marks
              me/panel-redraw-function #'me/board-refresh) ;. the columns are placed for one width and one font
  (me/panel-mode 1))

;;;###autoload
(defun me/board ()
  "Show the board of the work tasks, one lane per TODO keyword.
Start on the current sprint when one is set.  See `me/board-mode' for the
keys that filter, open a task and export the HTML board."
  (interactive)
  (with-current-buffer (get-buffer-create "*Board*")
    (unless (derived-mode-p 'me/board-mode)
      (me/board-mode)
      (setq me/board--filters (and (me/board--sprint-range 0) (list :sprint 0))))
    (pop-to-buffer-same-window (current-buffer))
    (me/board-refresh)))

(provide 'me-board)
;;; me-board.el ends here
