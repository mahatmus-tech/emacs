;;; me-day-decide.el --- What waits for a decision, one item at a time -*- lexical-binding: t -*-

;;; Commentary:

;; `me/day-decisions' is the queue of everything that waits for a decision
;; of the user; the day panel counts it.  `me/decide' shows it in *Zerar*,
;; one item at a time: the next one comes when the item shown leaves the
;; queue or changes its state or date, whoever changed it.

;;; Code:

(require 'cl-lib)
(require 'crm)
(defvar crm-prompt) ;. new in Emacs 31
(require 'seq)
(require 'me-day)

(declare-function me/org-file "ext:custom" (rel))
(declare-function me/spec-agents "me-spec-agents" ())
(declare-function me/spec-cockpit-waiting "me-spec-cockpit" ())
(defvar me/spec-store)

;;; The queue

(defun me/day--decision (kind title detail key sig target &optional item)
  "Return the item of the queue of KIND with TITLE, DETAIL, KEY and SIG.
KEY names it from one reading to the next and SIG is what tells it apart
once decided.  TARGET is what it opens and ITEM what its keys write to."
  (list :kind kind :title title :detail detail :key key :sig sig :target target :item item))

(defun me/day--agent-decisions (state kind detail)
  "Return the items of KIND of the sessions in STATE, described as DETAIL.
The sessions are those of the active `me/panel-scope'."
  (cl-loop for agent in (and (require 'me-spec-agents nil t) (me/spec-agents))
           for dir = (plist-get agent :dir)
           when (and (eq (plist-get agent :state) state) (me/day--path-in-scope-p dir))
           collect (me/day--decision kind (file-name-nondirectory (directory-file-name dir)) detail
                                     (format "agent::%s" (plist-get agent :buffer)) t
                                     (plist-get agent :buffer))))

(defun me/day--openspec-waiting ()
  "Return what `me/spec-cockpit-waiting' says, or nil.
Without a store there is nothing; an error reading it is only logged, so
the panels always open."
  (and (require 'me-spec-cockpit nil t)
       (bound-and-true-p me/spec-store)
       (file-directory-p me/spec-store)
       (with-demoted-errors "Day panel, OpenSpec: %S"
         (me/spec-cockpit-waiting))))

(defun me/day--task-sig (marker)
  "Return the state and the dates of the heading at MARKER."
  (org-with-point-at marker
    (list (org-get-todo-state) (org-entry-get nil "SCHEDULED") (org-entry-get nil "DEADLINE"))))

(defun me/day--late-decisions (projects today &optional same)
  "Return the items of the tasks and milestones of PROJECTS late on TODAY.
By date.  A heading that is both is there once; a waiting task and the
headings of the inbox file, which are items of their own, are not.
With SAME, return instead those whose earliest date is TODAY."
  (let ((before (if same #'string= #'string<))
        (inbox (me/org-file "agenda/inbox.org"))
        (seen (make-hash-table :test #'equal))
        found)
    (dolist (project projects)
      (let ((milestones (plist-get project :milestones)))
        (dolist (task (append (if same
                                  milestones
                                (seq-filter (lambda (m) (eq (plist-get m :risk) 'late)) milestones))
                              (plist-get project :tasks)))
          (let ((marker (plist-get task :marker)))
            (unless (or (gethash marker seen)
                        (equal (plist-get task :state) "WAIT")
                        (file-equal-p (plist-get task :file) inbox))
              (org-with-point-at marker
                (let* ((scheduled (me/org-milestone--date "SCHEDULED"))
                       (deadline (me/org-milestone--date "DEADLINE"))
                       (date (car (sort (delq nil (list scheduled deadline)) #'string<))))
                  (when (and date (funcall before date today)
                             (not (equal (org-get-todo-state) "WAIT"))
                             (not (org-entry-is-done-p)))
                    (puthash marker t seen)
                    (let* ((kind (if (and deadline (funcall before deadline today)) 'deadline 'scheduled))
                           (days (- (me/dashboard--day-number today)
                                    (me/dashboard--day-number
                                     (if (eq kind 'deadline) deadline scheduled)))))
                      (push (cons date
                                  (me/day--decision
                                   (if same 'today 'late) (plist-get task :title)
                                   (format "%s · %s"
                                           (if (member task milestones)
                                               (me/day--reason 'milestone (- days))
                                             (me/day--reason kind days))
                                           (plist-get project :label))
                                   (me/day--key task) (me/day--task-sig marker) marker))
                            found))))))))))
    (mapcar #'cdr (sort (nreverse found) (lambda (a b) (string< (car a) (car b)))))))

(defun me/day--inbox-decisions (tasks projects)
  "Return the items of the inbox TASKS of `me/daily-inbox-tasks'.
A task the dashboard PROJECTS also hold takes its key there, so that one
put off is out of the queue of the day panel too."
  (let ((keys (make-hash-table :test #'equal)))
    (dolist (project projects)
      (dolist (task (plist-get project :tasks))
        (puthash (cons (plist-get task :file) (marker-position (plist-get task :marker)))
                 (me/day--key task) keys)))
    (mapcar (lambda (task)
              (let ((title (plist-get task :title))
                    (place (plist-get task :place)))
                (me/day--decision
                 'inbox title (plist-get task :state)
                 (or (gethash place keys) (format "%s::%s" (car place) title))
                 (list (plist-get task :state) (plist-get task :scheduled) (plist-get task :deadline))
                 place)))
            tasks)))

(defun me/day--wait-decisions (projects)
  "Return the items of the waiting tasks of PROJECTS, the inbox file left out."
  (let ((inbox (me/org-file "agenda/inbox.org")))
    (cl-loop for project in projects
             nconc (cl-loop for task in (plist-get project :tasks)
                            when (and (equal (plist-get task :state) "WAIT")
                                      (not (file-equal-p (plist-get task :file) inbox)))
                            collect (me/day--decision
                                     'wait (plist-get task :title)
                                     (concat "WAIT · " (plist-get project :label))
                                     (me/day--key task)
                                     (me/day--task-sig (plist-get task :marker))
                                     (plist-get task :marker))))))

(defun me/day-decisions (&optional scope)
  "Return what waits for a decision of the user in SCOPE, the queue.
In this order: sessions that wait for an answer (`agent'), OpenSpec
questions (`question'), changes with only tasks of the user (`change'),
sessions that finished (`finished'), late tasks and milestones (`late'),
open inbox tasks (`inbox') and waiting tasks (`wait').  Each is a plist
\(:kind :title :detail :key :sig :target :item); see `me/day--decision'."
  (let* ((model (me/day--read scope))
         (projects (me/dashboard--projects (plist-get model :data)))
         (me/panel-scope scope)
         (waiting (me/day--openspec-waiting)))
    (append
     (me/day--agent-decisions 'waiting 'agent "agente espera você")
     (mapcar (lambda (item)
               (let ((id (format "%s %s" (plist-get item :owner) (plist-get item :id))))
                 (me/day--decision 'question (plist-get item :title) id
                                   (concat "question::" id) t item item)))
             (plist-get waiting :questions))
     (mapcar (lambda (change)
               (let ((name (plist-get change :change))
                     (open (plist-get change :open)))
                 (me/day--decision 'change name
                                   (format "%d task%s sua%s" (length open)
                                           (if (cdr open) "s" "") (if (cdr open) "s" ""))
                                   (concat "change::" name) t (car open) change)))
             (plist-get waiting :changes))
     (me/day--agent-decisions 'finished 'finished "agente terminou")
     (me/day--late-decisions projects (me/dashboard--today))
     (me/day--inbox-decisions (plist-get model :inbox-tasks) projects)
     (me/day--wait-decisions projects))))

;;; The round that closes the day

(defun me/day--clock-decision (model projects)
  "Return the item of the clock that runs in MODEL, or nil.
Its project is named as in PROJECTS.  Its sig is the start of the clock:
it leaves the round when the clock stops."
  (when-let* ((running (seq-find (lambda (c) (not (plist-get c :end))) (plist-get model :clocks)))
              (clock (car (me/day--focus (list running) projects)))
              (marker (plist-get clock :target)))
    (me/day--decision 'clock (plist-get clock :title)
                      (format "desde %s · %s" (me/day--clock (plist-get clock :start))
                              (plist-get clock :project))
                      (format "clock::%s::%s" (plist-get clock :file) (plist-get clock :title))
                      (plist-get clock :start) marker)))

(defun me/day--dated-inbox (model projects today)
  "Return (today . ITEMS) and (late . ITEMS) of the dated inbox tasks of MODEL.
Those whose earliest date is TODAY or before it, keyed as in PROJECTS."
  (let (now late)
    (dolist (task (plist-get model :inbox-tasks))
      (when-let* ((date (car (sort (cl-loop for key in '(:scheduled :deadline)
                                            for stamp = (plist-get task key)
                                            when stamp collect (substring stamp 1 11))
                                   #'string<)))
                  ((not (string< today date)))
                  ((not (equal (plist-get task :state) "WAIT"))))
        (let ((item (car (me/day--inbox-decisions (list task) projects))))
          (plist-put item :kind (if (equal date today) 'today 'late))
          (plist-put item :detail (concat (if (equal date today) "para hoje" "atrasada") " · inbox"))
          (if (equal date today) (push item now) (push item late)))))
    (list (cons 'today (nreverse now)) (cons 'late (nreverse late)))))

(defun me/day-closing-items (&optional scope)
  "Return what is left of the day in SCOPE, the items of the closing round.
In this order: the task whose clock runs (`clock'), the open tasks and
milestones scheduled or due today (`today') and the late ones (`late')."
  (let* ((model (me/day--read scope))
         (projects (me/dashboard--projects (plist-get model :data)))
         (today (me/dashboard--today))
         (me/panel-scope scope)
         (clock (me/day--clock-decision model projects))
         (inbox (me/day--dated-inbox model projects today)))
    (append
     (and clock (list clock))
     (seq-remove (lambda (item) ;. the task of the clock is in the round as the clock
                   (and clock (equal (me/decide--marker (plist-get item :target))
                                     (plist-get clock :target))))
                 (append (me/day--late-decisions projects today t)
                         (alist-get 'today inbox)
                         (me/day--late-decisions projects today)
                         (alist-get 'late inbox))))))

;;; The colours of the states

(defconst me/decide--faces ;> theme faces, never `me/panel-colors': text needs the contrast
  '((late . error) (wait . warning) (plan . success) (done . org-done))
  "The face of each meaning of `me/panel-colors' in the text of *Zerar*.")

(defun me/decide--in (meaning text)
  "Return TEXT in the face of MEANING, or as it is when MEANING is nil."
  (if meaning
      (propertize text 'face (alist-get meaning me/decide--faces))
    text))

(defun me/decide--state (state)
  "Return the Org STATE in its colour, or nil without a state."
  (and state (me/decide--in (pcase state ("NEXT" 'plan) ("WAIT" 'wait)) state)))

(defun me/decide--date (state word day text)
  "Return WORD and TEXT, a date of a task in STATE, in the colour of DAY.
DAY is \"YYYY-MM-DD\".  It is late when before today, unless STATE is
\"WAIT\": the queue does not count a waiting task as late."
  (propertize (concat word " " text) 'face
              (if (and (not (equal state "WAIT")) (string< day (me/dashboard--today)))
                  (alist-get 'late me/decide--faces)
                'shadow)))

;;; The round of the week

(defun me/day--milestones-said (project risk one many)
  "Return how many milestones of PROJECT are in the state RISK, or nil.
ONE and MANY are the words of the state for one milestone and for more."
  (let ((n (seq-count (lambda (m) (eq (plist-get m :risk) risk)) (plist-get project :milestones))))
    (and (> n 0) (format "%d marco%s %s" n (if (= n 1) "" "s") (if (= n 1) one many)))))

(defun me/day--project-reasons (project)
  "Return why the dashboard PROJECT is to be reviewed, a list of texts.
In this order: its milestones late, then at risk; nothing closed in 14
days; and open tasks in TODO with none in NEXT."
  (delq nil
        (list
         (when-let* ((said (me/day--milestones-said project 'late "atrasado" "atrasados")))
           (me/decide--in 'late said))
         (when-let* ((said (me/day--milestones-said project 'risk "em risco" "em risco")))
           (me/decide--in 'wait said))
         (and (eql (plist-get project :closed14) 0) "nada fechado em 14 dias")
         (and (not (plist-get project :next))
              (seq-some (lambda (task) (equal (plist-get task :state) "TODO")) (plist-get project :tasks))
              (me/decide--in 'wait "sem NEXT")))))

(defun me/day-week-items (&optional scope)
  "Return the projects of SCOPE to review, the items of the round of the week.
In the order of the dashboard, one for each file of the areas that has
open tasks and a reason of `me/day--project-reasons'."
  (cl-loop for project in (me/dashboard--projects (plist-get (me/day--read scope) :data))
           for reasons = (and (plist-get project :area) ;. the inbox and loose files are not projects
                              (plist-get project :tasks)
                              (me/day--project-reasons project))
           when reasons
           collect (let ((file (plist-get project :file)))
                     (me/day--decision 'project (plist-get project :label)
                                       (string-join reasons " · ")
                                       (concat "project::" file) t file project))))

;;; The panel

(declare-function me/spec--item-markdown "me-spec" (item))
(declare-function me/spec-cockpit--accept-item "me-spec-cockpit" (item))
(declare-function me/spec-cockpit--answer-item "me-spec-cockpit" (item text))
(declare-function me/spec-cockpit--confirm-task "me-spec-cockpit" (item))
(declare-function org-fold-show-context "org-fold" (&optional key))

(defface me/decide-title '((t :inherit bold :height 1.3)) ;> the title of the item to decide
  "Face of the title of the item *Zerar* shows."
  :group 'org)

(defconst me/decide--kinds
  '((clock . "Relógio rodando") (today . "Para hoje") ;. only in the round that closes the day
    (agent . "Agente esperando") (question . "Pergunta") (change . "Change com tasks suas")
    (finished . "Agente terminou") (late . "Atrasado") (inbox . "Inbox") (wait . "Em WAIT")
    (project . "Projeto")) ;. only in the round of the week
  "The name of each kind of item, in the order of the queue.")

(defconst me/decide--kind-meanings ;> nil, a project, stays subdued
  '((late . late) (agent . wait) (question . wait) (change . wait) (inbox . wait) (wait . wait)
    (clock . plan) (today . plan) (finished . done))
  "The meaning of each kind of item, see `me/decide--faces'.")

(defun me/decide--icon (kind)
  "Return the icon of the type of an item of KIND, or \"\"."
  (me/panel-icon (alist-get (pcase kind
                              ((or 'agent 'finished) 'agent)
                              ((or 'clock 'today 'late 'wait) 'task)
                              (_ kind))
                            me/panel-type-icons)))

(defvar-local me/decide--item nil "The item shown, or nil.")
(defvar-local me/decide--queue nil "The items of the round, as last read.")
(defvar-local me/decide--all nil "Every item of the queue, as last read.")
(defvar-local me/decide--decided nil "What left the queue in this round, each (KEY SIG SESSION).")
(defvar-local me/decide--kind nil "The only kind shown, or nil.")
(defvar-local me/decide--scope nil "The scope of the last reading.")
(defvar-local me/decide--drawn nil "The key of the item in the buffer, or nil.")
(defvar-local me/decide--round nil "The round with a page at its end: `day', `week' or nil.")

(defun me/decide--session-p (item)
  "Non-nil when ITEM is a session: it is never put off, and comes back anew."
  (memq (plist-get item :kind) '(agent finished)))

(defun me/decide--find (key items)
  "Return the item of KEY among ITEMS."
  (seq-find (lambda (item) (equal (plist-get item :key) key)) items))

(defun me/decide--next (round)
  "Return the item of ROUND that follows the one shown in the last round."
  (let* ((old (mapcar (lambda (item) (plist-get item :key)) me/decide--queue))
         (tail (member (plist-get me/decide--item :key) old)))
    (or (seq-some (lambda (key) (me/decide--find key round))
                  (append (cdr tail) (seq-take old (- (length old) (length tail)))))
        (car round))))

(defun me/decide--read ()
  "Read the queue again and keep the item shown, or take the one that follows.
An item that left the queue, or with another state or date, is decided;
one decided that is back as it was, by an undo, is shown again."
  (let ((all (pcase me/decide--round
               ('day (me/day-closing-items me/panel-scope))
               ('week (me/day-week-items me/panel-scope))
               (_ (me/day-decisions me/panel-scope))))
        (hidden (me/day--hidden))
        restored)
    (setq me/decide--decided
          (seq-remove (pcase-lambda (`(,key ,sig ,session))
                        (when-let* ((new (me/decide--find key all))
                                    ((or session (equal sig (plist-get new :sig)))))
                          (unless session (push key restored))
                          t))
                      me/decide--decided))
    (when (equal me/decide--scope me/panel-scope) ;. what another scope leaves out was not decided
      (dolist (old me/decide--all)
        (let* ((key (plist-get old :key))
               (new (me/decide--find key all)))
          (when (and (not (and new (equal (plist-get new :sig) (plist-get old :sig))))
                     (not (member key restored))
                     (not (assoc key me/decide--decided))
                     (or (not (me/decide--session-p old))
                         (equal key (plist-get me/decide--item :key))))
            (push (list key (plist-get old :sig) (me/decide--session-p old))
                  me/decide--decided)))))
    (when (and me/decide--round me/decide--kind ;. a kind that ran out does not stand for the whole round
               (not (seq-some (lambda (item)
                                (and (eq (plist-get item :kind) me/decide--kind)
                                     (not (member (plist-get item :key) hidden))
                                     (not (assoc (plist-get item :key) me/decide--decided))))
                              all)))
      (setq me/decide--kind nil))
    (let ((round (seq-filter
                  (lambda (item)
                    (and (or (not me/decide--kind) (eq (plist-get item :kind) me/decide--kind))
                         (or (me/decide--session-p item)
                             (not (or (member (plist-get item :key) hidden)
                                      (assoc (plist-get item :key) me/decide--decided))))))
                  all)))
      (setq me/decide--item (or (seq-find (lambda (item) (member (plist-get item :key) restored)) round)
                                (me/decide--find (plist-get me/decide--item :key) round)
                                (me/decide--next round))
            me/decide--queue round
            me/decide--all all
            me/decide--scope me/panel-scope))))

(defun me/decide--marker (place)
  "Return the marker of PLACE, a marker or a (FILE . POS)."
  (if (markerp place)
      place
    (with-current-buffer (or (find-buffer-visiting (car place))
                             (find-file-noselect (car place)))
      (org-with-wide-buffer
       (goto-char (cdr place))
       (point-marker)))))

(defun me/decide--task (item)
  "Return the (TITLE . MARKER) of the Org task of ITEM, or nil."
  (when (memq (plist-get item :kind) '(clock today late inbox wait))
    (cons (plist-get item :title) ;. as read, not the heading there now: the task action refuses when they differ
          (me/decide--marker (plist-get item :target)))))

(defun me/decide--line-task ()
  "Return the (TITLE . MARKER) of the line of point, in a project, or nil."
  (get-text-property (line-beginning-position) 'me/decide-task))

(defun me/decide--project-tasks (project)
  "Return (TITLE . MARKER) of each line of PROJECT: milestones and open tasks."
  (delete-dups
   (mapcar (lambda (each) (cons (plist-get each :title) (plist-get each :marker)))
           (append (me/decide--project-milestones project) (plist-get project :tasks)))))

(defun me/decide--item-tasks (item)
  "Return every (TITLE . MARKER) a mark of ITEM may stand for."
  (if (eq (plist-get item :kind) 'project)
      (me/decide--project-tasks (plist-get item :item))
    (when-let* ((task (me/decide--task item)))
      (list task))))

(defun me/decide--mark-rows ()
  "Return the task a mark at point stands for: in a project, that of the line."
  (if (eq (plist-get me/decide--item :kind) 'project)
      (when-let* ((task (me/decide--line-task)))
        (list task))
    (me/decide--tasks)))

(defun me/decide--tasks ()
  "Return the task of the item shown, for the shared task keys.
In a project it is that of the line; on another line, all of them."
  (or (and (eq (plist-get me/decide--item :kind) 'project)
           (me/decide--line-task)
           (list (me/decide--line-task)))
      (me/decide--item-tasks me/decide--item)))

;;; What a project shows

(defun me/decide--days-ago (n)
  "Return the date N days before today."
  (me/dashboard--day-string (- (me/dashboard--day-number (me/dashboard--today)) n)))

(defun me/decide--project-closed (project)
  "Return what PROJECT closed in about 7 days and how its open count changed.
The change is said only when the history has a day of 7 days ago or
before; else only the closed count since that day."
  (let* ((limit (me/decide--days-ago 7))
         (balance (me/dashboard--project-balance project (me/dashboard--base-day 7)))
         (balance (and balance (not (string< limit (plist-get balance :from))) balance))
         (from (if balance (plist-get balance :from) limit))
         (closed (if balance
                     (plist-get balance :closed)
                   (me/dashboard--closed-since (plist-get project :closed-days) from))))
    (concat (format "desde %s: " (me/dashboard--short-day from))
            (me/decide--in (and (> closed 0) 'done)
                           (format "%d fechada%s" closed (if (= closed 1) "" "s")))
            (and balance (format " · abertas %d → %d" (plist-get balance :before) (plist-get balance :open))))))

(defun me/decide--project-next (project)
  "Return (TASK . REASON), the task suggested as the next of PROJECT, or nil.
The rules are those of `me/day--rank'; the tasks put off and those in
NEXT are left out."
  (let* ((today (me/dashboard--today))
         (candidates (seq-remove (lambda (c) (equal (plist-get (car c) :state) "NEXT"))
                                 (me/day--candidates project (me/day--hidden) today)))
         (ranked (cl-loop for candidate in candidates
                          for rank = (me/day--rank candidate project (car candidates) today)
                          when rank collect (cons rank (car candidate))))
         (first (car (sort ranked (lambda (a b) ;. stable: the order of the file breaks ties
                                    (pcase-let ((`((,r1 ,k1 ,_) . ,_) a)
                                                (`((,r2 ,k2 ,_) . ,_) b))
                                      (if (= r1 r2) (string< k1 k2) (< r1 r2))))))))
    (and first (cons (cdr first) (nth 2 (car first))))))

(defun me/decide--project-line (title marker text)
  "Return TEXT as the line of the task TITLE at MARKER, with its mark."
  (let ((task (cons title marker)))
    (propertize (concat (and (seq-find (lambda (mark) (me/panel--same-task-p mark task)) me/panel--marks)
                             (propertize "● " 'face 'warning))
                        text)
                'me/decide-task task)))

(defun me/decide--project-task (task)
  "Return the line of the open TASK of a project."
  (let ((marker (plist-get task :marker)))
    (me/decide--project-line
     (plist-get task :title) marker
     (org-with-point-at marker ;. the marks are read after it, in the panel
       (let ((state (plist-get task :state))
             (priority (plist-get task :priority))
             (scheduled (me/org-milestone--date "SCHEDULED"))
             (deadline (me/org-milestone--date "DEADLINE")))
         (concat (me/decide--state state) "  "
                 (and priority (format "[#%c] " priority))
                 (plist-get task :title)
                 (and scheduled (concat "  " (me/decide--date state "agendada" scheduled scheduled)))
                 (and deadline (concat "  " (me/decide--date state "prazo" deadline deadline)))))))))

(defun me/decide--project-milestones (project)
  "Return the milestones of PROJECT late or at risk, those it shows."
  (seq-filter (lambda (m) (memq (plist-get m :risk) '(late risk)))
              (plist-get project :milestones)))

(defun me/decide--project-page (project)
  "Return the :suggested and :open of PROJECT, as `me/decide--choices' takes."
  (let ((next (me/decide--project-next project)))
    (list :suggested (and next (list (list :target (plist-get (car next) :marker))))
          :open (cl-loop for task in (plist-get project :tasks)
                         when (equal (plist-get task :state) "TODO")
                         collect (cons task (plist-get project :label))))))

(defun me/decide--project-body (project)
  "Return what is needed to decide PROJECT."
  (let* ((milestones (me/decide--project-milestones project))
         (shown (mapcar (lambda (m) (plist-get m :marker)) milestones))
         (tasks (seq-remove (lambda (task) (member (plist-get task :marker) shown))
                            (plist-get project :tasks)))
         (next-p (lambda (task) (equal (plist-get task :state) "NEXT")))
         (suggested (and (not (plist-get project :next)) ;. `y' refuses there
                         (me/decide--project-next project))))
    (string-join
     (delq nil
           (list
            (me/decide--project-closed project)
            (and milestones
                 (mapconcat (lambda (m)
                              (let ((face (me/dashboard--risk-face (plist-get m :risk))))
                                (me/decide--project-line
                                 (plist-get m :title) (plist-get m :marker)
                                 (concat (propertize "⚑" 'face face) " " (plist-get m :title)
                                         "  " (propertize (concat "prazo " (plist-get m :deadline)) 'face face)
                                         (when-let* ((forecast (plist-get m :forecast)))
                                           (propertize (concat " · " forecast) 'face 'shadow))))))
                            milestones "\n"))
            (and suggested
                 (format "%s %s%s" (me/decide--in 'plan "Sugestão:") (plist-get (car suggested) :title)
                         (propertize (concat " · " (cdr suggested)) 'face 'shadow)))
            (and tasks
                 (mapconcat #'me/decide--project-task
                            (append (seq-filter next-p tasks) (seq-remove next-p tasks))
                            "\n"))))
     "\n\n")))

(defun me/decide--body (item)
  "Return what is needed to decide ITEM."
  (pcase (plist-get item :kind)
    ('question (string-trim (me/spec--item-markdown (plist-get item :item))))
    ('change (mapconcat (lambda (task) (string-trim (me/spec--item-markdown task)))
                        (plist-get (plist-get item :item) :open) "\n\n"))
    ((or 'agent 'finished) "A sessão está no buffer dela; RET abre.")
    ('project (me/decide--project-body (plist-get item :item)))
    (_ (org-with-point-at (cdr (me/decide--task item))
         (let ((state (org-get-todo-state))
               (scheduled (org-entry-get nil "SCHEDULED"))
               (deadline (org-entry-get nil "DEADLINE"))
               (end (save-excursion (outline-next-heading) (point))))
           (org-end-of-meta-data t)
           (string-join
            (cons (string-join (delq nil (list (me/decide--state state)
                                               (and scheduled (me/decide--date state "agendada" (substring scheduled 1 11) scheduled))
                                               (and deadline (me/decide--date state "prazo" (substring deadline 1 11) deadline))))
                               "  ")
                  (seq-take (split-string (string-trim (buffer-substring-no-properties
                                                        (min (point) end) end))
                                          "\n")
                            30))
            "\n"))))))

(defun me/decide--keys (item)
  "Return the line that names the keys that decide ITEM."
  (concat (pcase (plist-get item :kind)
            ('question (if (plist-get (plist-get item :item) :review)
                           "y aceitar · e responder · RET abrir · x x adiar"
                         "e responder · RET abrir · x x adiar"))
            ('change "y confirmar a primeira task · RET abrir tasks.md · x x adiar")
            ((or 'agent 'finished) "RET abrir a sessão")
            ('project (concat (unless (plist-get (plist-get item :item) :next) "y sugestão para NEXT · ")
                              "e escolher · t estado · s agendar · d prazo · "
                              ", prioridade · z nota · w mover · i relógio · m marcar · RET abrir · "
                              "x x deixar como está"))
            (_ (concat "t estado · s agendar · d prazo · , prioridade · z nota · w mover · i relógio · m marcar · RET abrir"
                       (unless (eq (plist-get item :kind) 'clock) " · x x adiar"))))
          (if (eq (plist-get item :kind) 'project) " · n p linha" " · n próximo")
          " · / tipo · u desfazer"))

;;; The page of tomorrow

(declare-function me/panel-task--act "me-panel-task"
                  (title marker function &optional buffers forget extra))
(declare-function me/panel-task--shown "me-panel-task" (title marker))
(declare-function me/panel-task--state-said "me-panel-task" ())

(defun me/decide--page-p ()
  "Non-nil when a round with an end is over and *Zerar* shows its page."
  (and me/decide--round (not me/decide--item)))

(defun me/decide--tomorrow ()
  "Return what the page of tomorrow shows, of the active scope.
A plist: :closed and :focus of today, :next the tasks in NEXT, :open the
tasks that may still be, both as (TASK . PROJECT), and :suggested, the
first of the queue of the day panel that are not in NEXT."
  (let* ((model (me/day--read me/panel-scope))
         (data (plist-get model :data))
         (projects (me/dashboard--projects data))
         next open)
    (dolist (project projects)
      (dolist (task (plist-get project :tasks))
        (pcase (plist-get task :state)
          ("NEXT" (push (cons task (plist-get project :label)) next))
          ("TODO" (push (cons task (plist-get project :label)) open)))))
    (list :closed (plist-get model :closed)
          :focus (me/day--focused (list :focus (plist-get model :clocks) :minute (me/day--minute)))
          :next (nreverse next)
          :open (nreverse open)
          :suggested (car (me/day--queue data me/panel-scope (me/day--hidden) t)))))

(defun me/decide--page ()
  "Insert the page that ends the round."
  (if (eq me/decide--round 'week)
      (me/decide--week-page)
    (me/decide--tomorrow-page)))

(defun me/decide--heading (title)
  "Return TITLE as the heading of a section of a page."
  (propertize title 'face 'me/panel-section))

(defun me/decide--page-part (title lines &optional count)
  "Insert the part TITLE of a page over LINES, with COUNT, their number when nil."
  (insert (me/day--section (me/decide--heading (format "%s (%d)" title (or count (length lines))))
                           (or lines '("nada")))))

(defun me/decide--put-off-items ()
  "Return the items of the round put off today."
  (let ((hidden (me/day--hidden)))
    (seq-filter (lambda (item) (and (not (me/decide--session-p item))
                                    (member (plist-get item :key) hidden)))
                me/decide--all)))

(defun me/decide--next-lines (page)
  "Return a line for each task in NEXT of PAGE."
  (mapcar (lambda (each) (format "%s · %s" (plist-get (car each) :title) (cdr each)))
          (plist-get page :next)))

(defun me/decide--tomorrow-page ()
  "Insert the page of tomorrow."
  (let ((page (me/decide--tomorrow)))
    (insert (me/decide--heading "Amanhã")
            (format ". Foco hoje: %s.\n" (me/day--focus-time (plist-get page :focus))))
    (me/decide--page-part "Fechadas hoje"
                          (mapcar (lambda (task) (format "%s  %s" (me/day--clock (plist-get task :minute))
                                                         (plist-get task :title)))
                                  (plist-get page :closed)))
    (me/decide--page-part "Adiadas"
                          (mapcar (lambda (item) (plist-get item :title)) (me/decide--put-off-items)))
    (me/decide--page-part "Em NEXT" (me/decide--next-lines page))
    (me/decide--page-part "Sugestões"
                          (mapcar (lambda (task) (format "%s · %s · %s" (plist-get task :title)
                                                         (plist-get task :project) (plist-get task :reason)))
                                  (plist-get page :suggested)))
    (insert "\n" (propertize "y primeira sugestão para NEXT · e escolher · RET daily do próximo dia útil · u desfazer" 'face 'shadow) "\n")))

(defun me/decide--week-page ()
  "Insert the page of the week, of the active scope.
The balance counts 7 days, and the closed tasks by project count from the
same day, so both add up."
  (let* ((projects (me/dashboard--projects (plist-get (me/day--read me/panel-scope) :data)))
         (balance (me/dashboard--balance projects 7))
         (base (or (me/dashboard--base-day 7) (me/decide--days-ago 7)))
         (total 0)
         (closed (cl-loop for project in projects
                          for n = (or (plist-get (me/dashboard--project-balance project base) :closed)
                                      ;; mixed, or without history: count the days themselves
                                      (me/dashboard--closed-since (plist-get project :closed-days) base))
                          when (> n 0)
                          collect (format "%s  %d" (plist-get project :label) n)
                          and do (cl-incf total n)))
         (waiting (me/day-decisions me/panel-scope))
         (count (lambda (word kind) ;. a count over zero takes the colour of its kind
                  (let ((n (seq-count (lambda (item) (eq (plist-get item :kind) kind)) waiting)))
                    (propertize (format "%s %d" word n) 'face
                                (if (> n 0)
                                    (alist-get (alist-get kind me/decide--kind-meanings) me/decide--faces)
                                  'shadow))))))
    (insert (me/decide--heading "Semana") "\n")
    (when balance
      (insert "\n")
      (me/dashboard--insert-balance balance t))
    (me/decide--page-part (concat "Fechadas desde " (me/dashboard--short-day base)) closed total)
    (me/decide--page-part "Em NEXT" (me/decide--next-lines (me/decide--tomorrow)))
    (me/decide--page-part "Deixados como estão"
                          (mapcar (lambda (item) (format "%s · %s" (plist-get item :title) (plist-get item :detail)))
                                  (me/decide--put-off-items)))
    (insert (me/day--section (me/decide--heading "Ainda esperam")
                             (list (format "%s · %s · %s" (funcall count "inbox" 'inbox)
                                           (funcall count "atrasadas" 'late) (funcall count "WAIT" 'wait)))))
    (insert "\n" (propertize "c fila inteira · v d dashboard · u desfazer" 'face 'shadow) "\n")))

(defun me/decide--to-next (marker)
  "Set the task or the list of tasks at MARKER to NEXT."
  (require 'me-panel-task)
  (me/panel-task--act (and (markerp marker)
                           (org-with-point-at marker
                             (me/panel-task--shown (org-get-heading t t t t) marker)))
                      marker
                      (lambda () (org-todo "NEXT") (me/panel-task--state-said))))

(defun me/decide--suggestion ()
  "Set the first suggestion of the page to NEXT."
  (let ((first (car (plist-get (me/decide--tomorrow) :suggested))))
    (unless first
      (user-error "Sem sugestão para aceitar"))
    (me/decide--to-next (plist-get first :target))))

(defun me/decide--choices (page)
  "Return (NAME . MARKER) of each task of PAGE that may go to NEXT.
The suggestions come first.  No name has a \";\", which separates them."
  (let* ((suggested (mapcar (lambda (task) (plist-get task :target)) (plist-get page :suggested)))
         (open (plist-get page :open))
         (first (delq nil (mapcar (lambda (marker)
                                    (seq-find (lambda (each) (equal (plist-get (car each) :marker) marker))
                                              open))
                                  suggested)))
         choices)
    (dolist (each (append first (seq-difference open first #'eq)) (nreverse choices))
      (let* ((base (string-replace ";" "," (format "%s · %s" (plist-get (car each) :title) (cdr each))))
             (name base)
             (n 1))
        (while (assoc name choices) ;. two tasks of one title in one project
          (setq name (format "%s <%d>" base (cl-incf n))))
        (push (cons name (plist-get (car each) :marker)) choices)))))

(defun me/decide--choose (page)
  "Ask for tasks of PAGE and set them to NEXT."
  (let* ((choices (or (me/decide--choices page)
                      (user-error "Nenhuma task para escolher")))
         (names (let ((crm-separator "[ ]*;[ ]*")
                      (crm-prompt "%p")) ;. the prompt names the separator already; Emacs 31 would put the regexp before it
                  (completing-read-multiple
                   "Para NEXT (separe com ;): "
                   (lambda (string predicate action) ;. keep the suggestions first
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action choices string predicate)))
                   nil t)))
         (markers (delete-dups (delq nil (mapcar (lambda (name) (cdr (assoc name choices)))
                                                 names)))))
    (when markers
      (me/decide--to-next markers))))

(declare-function me/daily-of "me-meeting" (day))

(defun me/decide--workday-after (date)
  "Return the noon of the first day from Monday to Friday after DATE."
  (let* ((time (org-time-string-to-time (concat date " 12:00")))
         (days (pcase (decoded-time-weekday (decode-time time)) (5 3) (6 2) (_ 1))))
    (time-add time (days-to-time days))))

(defun me/decide--to-title ()
  "Put point on the title of the item."
  (goto-char (point-min))
  (forward-line 2))

(defun me/decide--restore (task line)
  "Put point on the line of TASK, a (TITLE . MARKER), else on LINE.
With neither, on the title."
  (goto-char (point-min))
  (while (and task (not (eobp))
              (not (when-let* ((here (me/decide--line-task)))
                     (me/panel--same-task-p here task))))
    (forward-line 1))
  (when (or (not task) (eobp))
    (if (not line)
        (me/decide--to-title)
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun me/decide--first-line (item)
  "Return the line above the title of ITEM: its kind, detail and position.
What has no colour of its own is subdued."
  (let* ((kind (plist-get item :kind))
         (line (format "%s · %s · %d de %d\n"
                       (me/decide--in (alist-get kind me/decide--kind-meanings)
                                      (concat (me/decide--icon kind) (alist-get kind me/decide--kinds)))
                       (plist-get item :detail)
                       (1+ (or (seq-position me/decide--queue item) 0))
                       (length me/decide--queue))))
    (add-face-text-property 0 (length line) 'shadow t line) ;. behind the faces already there
    line))

(defun me/decide--draw ()
  "Draw the item shown and the counts of the round.
In a project drawn again, point stays on its task, else on its line."
  (let* ((inhibit-read-only t)
         (item me/decide--item)
         (hidden (me/day--hidden))
         (project (eq (plist-get item :kind) 'project))
         (same (and project (equal (plist-get item :key) me/decide--drawn)))
         (line (and same (line-number-at-pos)))
         (task (and same (me/decide--line-task))))
    (me/panel-header
     (propertize "Zerar" 'face 'bold)
     (format "   %d esperam · %d decididos · %d adiados"
             (length me/decide--all) (length me/decide--decided)
             (seq-count (lambda (each) (and (not (me/decide--session-p each))
                                            (member (plist-get each :key) hidden)))
                        me/decide--all))
     (and me/decide--kind (format " · só %s" (alist-get me/decide--kind me/decide--kinds)))
     (pcase me/decide--round ('day " · fechando o dia") ('week " · revisando a semana")))
    (me/panel--count-marks)
    (erase-buffer)
    (cond
     ((me/decide--page-p) (me/decide--page))
     ((not item)
        (insert (format "%s. Decididos nesta rodada: %d.\n"
                        (if me/decide--all "Nada mais nesta rodada" "Nada espera decisão")
                        (length me/decide--decided))))
     (t
      (let* ((task (me/decide--task item))
             (marked (and task (seq-find (lambda (mark) (me/panel--same-task-p mark task))
                                         me/panel--marks))))
        (insert (me/decide--first-line item)
                "\n"
                (if marked (propertize "● " 'face 'warning) "")
                (propertize (plist-get item :title) 'face 'me/decide-title)
                "\n\n"
                (me/decide--body item)
                "\n\n"
                (propertize (me/decide--keys item) 'face 'shadow)
                "\n"))))
    (setq me/decide--drawn (plist-get item :key))
    (if project
        (me/decide--restore task line)
      (goto-char (point-min)))))

(defun me/decide-refresh ()
  "Read the queue again and draw the item to decide."
  (interactive)
  (unless (derived-mode-p 'me/decide-mode) ;. it erases the buffer: never any other one
    (user-error "Só o Zerar pode ser redesenhado"))
  (me/decide--read)
  (me/decide--draw))

(defun me/decide--show-marks ()
  "Read the queue again, drop the marks of tasks that left it and draw."
  (me/decide--read)
  (when me/panel--marks
    (let ((tasks (mapcan #'me/decide--item-tasks me/decide--all))
          (places (make-hash-table :test #'equal)))
      (dolist (task tasks)
        (puthash (me/panel--key task) task places))
      (setq me/panel--marks
            (delq nil (mapcar (lambda (mark) (me/panel--find-mark mark tasks places))
                              me/panel--marks)))))
  (me/decide--draw))

;;; Moving and filtering

(defun me/decide--show (item)
  "Show ITEM, from what was read."
  (setq me/decide--item item)
  (me/decide--draw))

(defun me/decide--move-line (step)
  "Go to the next line of a task when STEP is 1, to the previous when -1.
Before the first one is the title.  Return nil when there is no line that
way: from the title up, or from the last one down."
  (let ((title (save-excursion (me/decide--to-title) (point)))
        (at (save-excursion
              (cl-loop while (and (zerop (forward-line step)) (not (eobp)))
                       when (me/decide--line-task) return (point)))))
    (cond (at (goto-char at))
          ((and (< step 0) (> (line-beginning-position) title)) (goto-char title)))))

(defun me/decide--move (step)
  "Show the item STEP places from the one shown, going round.
The queue is read again first: its places are those of the last reading.
In a project STEP goes through its lines, and past them to another item."
  (me/decide--read)
  (let ((at (seq-position me/decide--queue me/decide--item))
        (lines (and (eq (plist-get me/decide--item :kind) 'project)
                    (equal (plist-get me/decide--item :key) me/decide--drawn))))
    (unless me/decide--queue
      (user-error "Nada para decidir"))
    (when lines
      (me/decide--draw))
    (unless (and lines (me/decide--move-line step))
      (me/decide--show (nth (mod (+ (or at 0) step) (length me/decide--queue)) me/decide--queue))
      (when (eq (plist-get me/decide--item :kind) 'project)
        (me/decide--to-title)))))

(defun me/decide-jump ()
  "Show an item of the round, chosen by its title."
  (interactive)
  (me/decide--read)
  (let (choices)
    (dolist (item me/decide--queue)
      (let ((name (plist-get item :title))
            (n 1))
        (while (assoc name choices) ;. two items of one title stay apart
          (setq name (format "%s <%d>" (plist-get item :title) (cl-incf n))))
        (push (cons name item) choices)))
    (unless choices
      (user-error "Nada para decidir"))
    (setq choices (nreverse choices))
    (me/decide--show (cdr (assoc (completing-read "Ir para: " choices nil t) choices)))))

(defun me/decide-filter ()
  "Show only the items of one kind."
  (interactive)
  (let ((choices (cl-loop for (kind . name) in me/decide--kinds
                          for n = (seq-count (lambda (item) (eq (plist-get item :kind) kind))
                                             me/decide--all)
                          when (> n 0) collect (cons (format "%s (%d)" name n) kind))))
    (unless choices
      (user-error "Nada para filtrar"))
    (setq me/decide--kind (cdr (assoc (completing-read "Tipo: " choices nil t) choices)))
    (me/decide-refresh)))

(defun me/decide-clear ()
  "Show every kind again; in a round with an end, go back to the whole queue."
  (interactive)
  (if me/decide--round
      (me/decide--reset nil)
    (setq me/decide--kind nil))
  (me/decide-refresh))

;;; Deciding

(defun me/decide--current ()
  "Read the queue again and return the item shown, still the same one.
Signal a `user-error' when it no longer waits."
  (let ((key (plist-get (or me/decide--item (user-error "Nada para decidir")) :key)))
    (me/decide-refresh)
    (unless (equal key (plist-get me/decide--item :key))
      (user-error "Já não espera decisão"))
    me/decide--item))

(defun me/decide--on-page (command)
  "Read the queue again and call COMMAND, still on the page of tomorrow.
The page of the week has nothing to do."
  (me/decide-refresh)
  (unless (me/decide--page-p)
    (user-error "Há itens novos na rodada"))
  (unless (eq me/decide--round 'day)
    (user-error "Nada para fazer nesta página"))
  (funcall command))

(defun me/decide-accept ()
  "Accept the decision of the question, or confirm the task of the change.
On the page of tomorrow, set the first suggestion to NEXT."
  (interactive)
  (cond ((me/decide--page-p) (me/decide--on-page #'me/decide--suggestion))
        ((eq (plist-get me/decide--item :kind) 'project) (me/decide--accept-next))
        (t (me/decide--accept-item))))

(defun me/decide--accept-next ()
  "Set the suggested task of the project shown to NEXT."
  (let* ((project (plist-get (me/decide--current) :item))
         (next (progn (when (plist-get project :next)
                        (user-error "Já tem NEXT; e escolhe mais"))
                      (or (me/decide--project-next project)
                          (user-error "Sem sugestão para aceitar")))))
    (me/decide--to-next (plist-get (car next) :marker))))

(defun me/decide--accept-item ()
  "Accept what the item shown proposes."
  (let* ((item (me/decide--current))
         (said (pcase (plist-get item :kind)
                 ('question
                  (unless (plist-get (plist-get item :item) :review)
                    (user-error "Sem decisão para aceitar; e para responder"))
                  (me/spec-cockpit--accept-item (plist-get item :item)))
                 ('change (me/spec-cockpit--confirm-task (plist-get item :target)))
                 (_ (user-error "Nada para aceitar aqui")))))
    (me/decide-refresh)
    (message "%s" said)))

(defun me/decide-answer ()
  "Write an answer to the question shown.
On the page of tomorrow, choose the tasks to set to NEXT."
  (interactive)
  (cond ((me/decide--page-p)
         (me/decide--on-page (lambda () (me/decide--choose (me/decide--tomorrow)))))
        ((eq (plist-get me/decide--item :kind) 'project)
         (me/decide--choose (me/decide--project-page (plist-get (me/decide--current) :item))))
        (t (me/decide--answer-item))))

(defun me/decide--answer-item ()
  "Ask for the answer of the question shown."
  (let ((item (me/decide--current)))
    (unless (eq (plist-get item :kind) 'question)
      (user-error "Só uma pergunta se responde"))
    (let ((said (me/spec-cockpit--answer-item (plist-get item :item) (read-string "Resposta: "))))
      (me/decide-refresh)
      (message "%s" (or said "Resposta vazia: nada foi escrito")))))

(defun me/decide-put-off ()
  "Leave the item shown out until tomorrow."
  (interactive)
  (let ((item (or me/decide--item (user-error "Nada para adiar"))))
    (when (me/decide--session-p item)
      (user-error "Uma sessão não se adia"))
    (when (eq (plist-get item :kind) 'clock)
      (user-error "O relógio rodando não se adia; i para"))
    (me/day--hide (plist-get item :key))
    (setq me/decide--item (me/decide--next (remove item me/decide--queue)))
    (me/decide-refresh)))

(defun me/decide-visit ()
  "Show the source of the item: session, question, tasks.md or Org heading.
On the page of tomorrow, show the daily of the next workday."
  (interactive)
  (if (me/decide--page-p)
      (me/decide--on-page
       (lambda () (me/daily-of (me/decide--workday-after (me/dashboard--today)))))
    (me/decide--visit-item)))

(defun me/decide--visit-item ()
  "Show the source of the item shown."
  (let* ((item (if me/decide--item (me/decide--current) ;. read again: its place may have moved
                 (user-error "Nada para abrir aqui")))
         (target (plist-get item :target)))
    (pcase (plist-get item :kind)
      ('project (let ((task (me/decide--line-task)))
                  (if task
                      (me/decide--visit-heading (cdr task))
                    (pop-to-buffer (find-file-noselect target)))))
      ((or 'agent 'finished) (pop-to-buffer target))
      ((or 'question 'change)
       (pop-to-buffer (find-file-noselect (plist-get target :source)))
       (widen)
       (goto-char (point-min))
       (forward-line (1- (plist-get target :line)))
       (when (eq (plist-get item :kind) 'question)
         (re-search-forward "^- Answer: \\(?:pending\\|decided by\\)" nil t)
         (forward-line 0)))
      (_ (me/decide--visit-heading (cdr (me/decide--task item)))))))

(defun me/decide--visit-heading (marker)
  "Show the Org heading at MARKER in another window."
  (pop-to-buffer (marker-buffer marker))
  (widen)
  (goto-char marker)
  (org-fold-show-context 'agenda))

;;; Mode and entry

(transient-define-prefix me/decide-verbs () ;> x in Zerar
  "Comandos que só o Zerar tem."
  [["Zerar"
    ("x" "adiar até amanhã" me/decide-put-off)]])

(define-derived-mode me/decide-mode special-mode "Zerar" ;> one decision at a time
  "Major mode of the `*Zerar*' buffer.
The keys are those of every panel (`me/panel-mode'): \\`y' accepts the
decision of a question or confirms the task of a change, \\`e' answers a
question, the task keys act on an Org task, \\`n' and \\`p' skip, \\`/'
shows one kind and \\`x' puts off (`me/decide-verbs').  In a project of the
review of the week, \\`n' and \\`p' go through its lines, on which the task
keys, \\`m' and \\`RET' act."
  (setq-local word-wrap t
              me/panel-redraw-function #'me/decide-refresh
              me/panel-task-function #'me/decide--tasks
              me/panel-visit-function #'me/decide-visit
              me/panel-move-function #'me/decide--move
              me/panel-jump-function #'me/decide-jump
              me/panel-filter-menu #'me/decide-filter
              me/panel-clear-function #'me/decide-clear
              me/panel-verb-menu 'me/decide-verbs
              me/panel-marks-function #'me/decide--show-marks
              me/panel-mark-rows-function #'me/decide--mark-rows
              me/panel-decide-functions (list :accept #'me/decide-accept :answer #'me/decide-answer))
  (me/panel-mode 1))

(defun me/decide--buffer ()
  "Return the buffer of the panel, in its mode."
  (with-current-buffer (get-buffer-create "*Zerar*")
    (unless (derived-mode-p 'me/decide-mode)
      (me/decide-mode))
    (current-buffer)))

;;;###autoload
(defun me/decide () ;> open *Zerar*, going on with the round
  "Show what waits for a decision, one item at a time."
  (interactive)
  (pop-to-buffer-same-window (me/decide--buffer))
  (me/decide-refresh))

(defun me/decide--reset (kind &optional round)
  "Forget the round: the next one has the items of KIND, or is a ROUND.
ROUND is `day', the round that closes the day, `week', the review of the
week, or nil."
  (with-current-buffer (me/decide--buffer)
    (setq me/decide--item nil
          me/decide--drawn nil
          me/decide--queue nil
          me/decide--all nil
          me/decide--decided nil
          me/decide--kind kind
          me/decide--round round)))

(defun me/decide-kind (kind)
  "Start a new round in *Zerar* with only the items of KIND."
  (me/decide--reset kind)
  (me/decide))

;;;###autoload
(defun me/day-close () ;> x f in the day panel
  "Start the round that closes the day: what is left of today and the late."
  (interactive)
  (me/decide--reset nil 'day)
  (me/decide))

;;;###autoload
(defun me/week-review () ;> x r in the day panel
  "Start the review of the week: the projects that need a look, one at a time."
  (interactive)
  (me/decide--reset nil 'week)
  (me/decide))

(provide 'me-day-decide)
;;; me-day-decide.el ends here
