;;; me-spec-cockpit.el --- An overview of the OpenSpec store -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (magit-section "3.3"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The second view of the me-spec package: a read-only buffer that shows
;; where the OpenSpec work stands, drawn like the dashboard and the board
;; of me-dashboard (totals in the header line, coloured headings, SVG
;; progress bars); me-panel holds what the three share.
;; "Runs" lists the headless steps of the supervisor and autopilot runs
;; going on now: what each does (planning, coding, evidence check, code
;; review, triage, fold, verifying), on which change, with which model,
;; effort and advisor, for how long, its last tool call and the next
;; step.  "Agents" lists the Claude sessions of this Emacs with their state,
;; model and effort (see me-spec-agents.el); "Deliveries" the changes with open Org tasks,
;; nearest deadline first; "Features" one entry per feature with its
;; supervisor status (the phase and the running change while it runs),
;; round, open goal items, pending questions, what the autopilot left in
;; the last round, and folded deferred candidates; "Changes" one entry per change with open tasks,
;; its task progress, open tasks and the Org tasks whose OPENSPEC property
;; names it (see me-spec-org.el); "Waiting for you" the changes whose open
;; tasks are all marked (user), folded; "Complete" the changes whose tasks are
;; all done, folded; "Finished" the features whose supervisor met the
;; goal with nothing left for you, folded too, and so are the "Idle"
;; features, those without a supervisor state file.  The feature and changes of the current worktree and
;; branch come first and expanded.
;;
;; A feature with a worktree and branch, and a delivery of its change,
;; show their merge request (read with glab in the background) and the
;; commits not pushed; `x o' opens it, `x P' asks a session to push and
;; open it, and `x C' closes a delivery: Org tasks DONE, then archive and Notion.
;;
;; `RET', `o' and `SPC' on an entry show its rendered source with the
;; me-spec view.  The package only reads the store; `g' reads it again,
;; and the buffer is drawn again by itself when a session changes state or
;; a store file changes.

;;; Code:

(require 'me-spec)
(require 'me-spec-org)
(require 'me-spec-agents)
(require 'project)
(require 'magit-section)
(require 'transient)
(require 'me-panel)

;;; Readers

;; Each reader takes the directory of a feature or change and returns plain
;; data, so the buffer code below only formats it.  A file that is missing
;; gives nil, never an error, and a block that does not match is skipped.

(defun me/spec-cockpit--state (feature-dir)
  "Return the state file of FEATURE-DIR as an alist of (KEY . VALUE).
The file holds key=value lines (phase, round, changes, reason); lines
without an equals sign are skipped.  Return nil when the file is missing."
  (let ((file (expand-file-name "state" feature-dir)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let (pairs)
          (while (not (eobp))
            (when (looking-at "\\([^=\n]+\\)=\\(.*\\)$")
              (push (cons (string-trim (match-string-no-properties 1))
                          (string-trim (match-string-no-properties 2)))
                    pairs))
            (forward-line 1))
          (nreverse pairs))))))

(defun me/spec-cockpit--goal (feature-dir)
  "Return (:open ITEMS :deferred ITEMS) read from goal.md of FEATURE-DIR.
An open item is a \"### Gn. title\" block whose first \"- Status:\" line
says open; a deferred item is a \"- DFn. text\" line, its title cut at
\". Source:\".  A deferred line is kept only while it waits for the
user: its Status is candidate or propose drafted, or it has no Status.
Each item is a plist (:id ID :title TITLE).  A missing file gives nil
for both."
  (let ((file (expand-file-name "goal.md" feature-dir))
        open deferred)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (me/spec--search-outside-fence "^### \\(G[0-9]+\\)\\. \\(.*\\)$")
          (let* ((id (match-string-no-properties 1))
                 (title (string-trim (match-string-no-properties 2)))
                 (block-end (save-excursion
                              (end-of-line)
                              (if (me/spec--search-outside-fence "^###? ")
                                  (match-beginning 0)
                                (point-max)))))
            (when (save-excursion
                    (and (re-search-forward "^- Status: *\\(\\S-+\\)" block-end t)
                         (equal (match-string-no-properties 1) "open")))
              (push (list :id id :title title) open))))
        (goto-char (point-min))
        (while (me/spec--search-outside-fence "^- \\(DF[0-9]+\\)\\. \\(.*\\)$")
          (let* ((id (match-string-no-properties 1))
                 (text (string-trim (match-string-no-properties 2)))
                 (cut (string-match "\\. Source:" text))
                 (status (and (string-match "Status: *\\(.*\\)\\'" text)
                              (match-string 1 text))))
            (when (or (null status)
                      (string-prefix-p "candidate" status)
                      (string-prefix-p "propose drafted" status))
              (push (list :id id :title (if cut (substring text 0 cut) text))
                    deferred))))))
    (list :open (nreverse open) :deferred (nreverse deferred))))

(defun me/spec-cockpit--pending (feature-dir feature)
  "Return the question items of FEATURE that wait for the user.
They are read from decisions.md in FEATURE-DIR.  A question waits when
its block has the line \"- Answer: pending\", or when the supervisor or
Claude decided it and the user has not reviewed it (\"- Answer: decided
by ..., pending the user's review\"); such an item carries :review t
and :reviews, the number of those lines (a round block of the supervisor
holds one per decision).  Each item is a plist as described in the
\"Parsing\" section of `me-spec'.  A missing file gives nil."
  (let ((file (expand-file-name "decisions.md" feature-dir)))
    (when (file-readable-p file)
      (delq nil
            (mapcar
             (lambda (item)
               (when (eq (plist-get item :kind) 'question)
                 (let* ((text (me/spec--item-markdown item))
                        (reviews (me/spec-cockpit--count-reviews text)))
                   (cond ((string-match-p "^- Answer: pending" text) item)
                         ((> reviews 0) ;. the supervisor, or Claude in a session, decided it
                          (append item (list :review t :reviews reviews)))))))
             (me/spec--parse-decisions file feature))))))

(defconst me/spec-cockpit--review-re "^- Answer: decided by .*pending the user's review.*$"
  "Answer line of a decision the user has not reviewed yet.")

(defun me/spec-cockpit--count-reviews (text)
  "Return how many decisions in TEXT wait for the user's review."
  (let ((n 0) (start 0))
    (while (string-match me/spec-cockpit--review-re text start)
      (setq n (1+ n) start (match-end 0)))
    n))

(defun me/spec-cockpit--tasks (change-dir change)
  "Return (:done N :total N :open ITEMS) for CHANGE, read from CHANGE-DIR.
The counts cover the checkbox tasks of tasks.md and tasks.done.md.  The
open items are the unchecked tasks of tasks.md, in file order, as
plists described in the \"Parsing\" section of `me-spec'."
  (let ((done 0) (total 0) open)
    (dolist (name '("tasks.done.md" "tasks.md"))
      (let ((file (expand-file-name name change-dir)))
        (when (file-readable-p file)
          (dolist (item (me/spec--parse-tasks file change))
            (setq total (1+ total))
            (if (string-prefix-p "[x]" (plist-get item :title))
                (setq done (1+ done))
              (when (equal name "tasks.md")
                (push item open)))))))
    (list :done done :total total :open (nreverse open))))

(defun me/spec-cockpit--parse-units (text)
  "Return the feature names of the supervisor units listed in TEXT.
TEXT is the output of `systemctl --user list-units' with --plain and
--no-legend: the first field of each line is a unit name, and the
units named opsx-supervise-NAME.service give NAME."
  (let (names)
    (dolist (line (split-string text "\n" t))
      (let ((unit (car (split-string line "[ \t]+" t))))
        (when (and unit
                   (string-match "\\`opsx-supervise-\\(.+\\)\\.service\\'" unit))
          (push (match-string 1 unit) names))))
    (nreverse names)))

(defun me/spec-cockpit--running ()
  "Return the names of the features whose supervisor unit is active.
Ask systemd once, from the home directory: the cockpit buffer inherits
the `default-directory' of the buffer it was opened from, which may be
a worktree removed since, and a process cannot start in a missing
directory.  Return nil when that fails, for instance with no systemctl
or no user session bus."
  (condition-case nil
      (let ((default-directory (expand-file-name "~/")))
        (me/spec-cockpit--parse-units
         (mapconcat #'identity
                    (process-lines "systemctl" "--user" "list-units"
                                   "--type=service" "--state=active" "--plain"
                                   "--no-legend" "opsx-supervise-*")
                    "\n")))
    (error nil)))

(defun me/spec-cockpit--status (state running-p)
  "Return the status text of a feature from its STATE alist and RUNNING-P.
That is \"running\" when RUNNING-P, else \"stopped: REASON\" when the
phase is stop (REASON is ? when empty), else \"phase PHASE\", else
\"no state\"."
  (let ((phase (cdr (assoc "phase" state)))
        (reason (cdr (assoc "reason" state))))
    (cond (running-p "running")
          ((equal phase "stop")
           (concat "stopped: " (if (member reason '(nil "")) "?" reason)))
          ((and phase (not (string-empty-p phase)))
           (concat "phase " phase))
          (t "no state"))))

(defun me/spec-cockpit--report-items (key)
  "Return the \"- \" lines after the last line KEY: in the current buffer.
KEY is open-questions or outside-the-diff, the lists of the review
verdict the autopilot copies into its report; each review round adds a
verdict, and the last one is what stayed unfixed."
  (goto-char (point-max))
  (when (re-search-backward (concat "^" key ":$") nil t)
    (forward-line 1)
    (let (items)
      (while (looking-at "^- \\(.*\\)$")
        (push (match-string-no-properties 1) items)
        (forward-line 1))
      (nreverse items))))

(defun me/spec-cockpit--report (file)
  "Return the autopilot report FILE as a plist, or nil when it is missing.
The plist holds :file, :result and :reason (from the closing \"- result:\"
line, nil while the autopilot still runs), and :open and :outside, the
open questions and the findings outside the diff of the last review."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (list :file file
            :result (and (re-search-forward
                          "^- result: autopilot result=\\(\\S-+\\) reason=\\(\\S-+\\)" nil t)
                         (match-string-no-properties 1))
            :reason (match-string-no-properties 2)
            :open (me/spec-cockpit--report-items "open-questions")
            :outside (me/spec-cockpit--report-items "outside-the-diff")))))

(defun me/spec-cockpit--decision-lines ()
  "Return the decisions under \"Decisions taken without the user\" here.
They are the \"- \" lines of that heading in the current buffer, each
cut to its bold lead when it has one; nil without the heading."
  (goto-char (point-min))
  (when (re-search-forward "^#+ Decisions taken without the user" nil t)
    (let ((end (save-excursion (if (re-search-forward "^#" nil t) (point) (point-max))))
          items)
      (while (re-search-forward "^- \\(.*\\)$" end t)
        (let ((text (match-string-no-properties 1)))
          (push (if (string-match "\\`\\*\\*\\(.+?\\)\\*\\*" text) (match-string 1 text) text)
                items)))
      (nreverse items))))

(defvar me/spec-cockpit--committed-cache (make-hash-table :test 'equal)
  "Decisions of a design.md as committed before a time, by (FILE . TIME).")

(defun me/spec-cockpit--committed-decisions (file time)
  "Return the decisions of FILE in the last store commit before TIME.
Nil when the store is not a git repository or had no such commit.
Cached: the answer for a commit before TIME does not change."
  (let ((key (cons file time)))
    (pcase (gethash key me/spec-cockpit--committed-cache 'miss)
      ('miss
       (puthash key
                (ignore-errors
                  (let ((default-directory (file-name-directory file)))
                    (with-temp-buffer
                      (when (zerop (call-process "git" nil t nil "log" "-1" "--format=%H"
                                                 (format "--before=@%d" (time-convert time 'integer))
                                                 "--" "design.md"))
                        (let ((sha (string-trim (buffer-string))))
                          (erase-buffer)
                          (when (and (not (string-empty-p sha))
                                     (zerop (call-process "git" nil t nil "show"
                                                          (concat sha ":./design.md"))))
                            (me/spec-cockpit--decision-lines)))))))
                me/spec-cockpit--committed-cache))
      (hit hit))))

(defun me/spec-cockpit--decisions (change &optional since)
  "Return the decisions CHANGE's design.md says were taken without the user.
See `me/spec-cockpit--decision-lines'.  With SINCE, a time, leave out
those the store already had in its last commit before SINCE, so a round
shows only its own.  Return nil when the file or the heading is missing."
  (when-let* ((dir (me/spec-org--change-dir change))
              (file (expand-file-name "design.md" dir))
              ((file-readable-p file)))
    (let ((now (with-temp-buffer
                 (insert-file-contents file)
                 (me/spec-cockpit--decision-lines))))
      (if (and now since)
          (seq-difference now (me/spec-cockpit--committed-decisions file since))
        now))))

(defun me/spec-cockpit--round (dir state)
  "Return the autopilot reports of the last round of the feature in DIR.
STATE is its state alist.  Each entry is (CHANGE . REPORT), REPORT a
plist from `me/spec-cockpit--report' or nil when that change has not
started, in the run order of the state's changes line."
  (let ((round (cdr (assoc "round" state))))
    (mapcar (lambda (change)
              (cons change (me/spec-cockpit--report
                            (expand-file-name (format "rounds/%s-%s.autopilot.md" round change)
                                              dir))))
            (split-string (or (cdr (assoc "changes" state)) "") "," t "[ \t]+"))))

(defun me/spec-cockpit--live (state reports)
  "Return where a running supervisor is, from its STATE and round REPORTS.
The plist holds :phase and, in the run phase, :change, the first change
whose report has no result line yet (the autopilot writes it when it
ends), with :index and :count, its place in the round."
  (let* ((phase (cdr (assoc "phase" state)))
         (current (and (equal phase "run")
                       (seq-position reports nil
                                     (lambda (entry _) (null (plist-get (cdr entry) :result)))))))
    (append (list :phase (if (member phase '(nil "")) "?" phase))
            (when current
              (list :change (car (nth current reports))
                    :index (1+ current) :count (length reports))))))

;;; Merge requests

(defvar me/spec-cockpit-mr-interval 300 ;> seconds before a branch's merge request is read from GitLab again; g reads at once
  "Seconds a merge request read by `me/spec-cockpit--mr' is reused.")

(defvar me/spec-cockpit--mrs (make-hash-table :test 'equal)
  "What is known of the merge request of each (DIR . BRANCH): (TIME . DATA).
TIME is when the last read started; DATA comes from
`me/spec-cockpit--mr-parse' and stays nil until a read ends.")

(defvar me/spec-cockpit--mr-tick 0
  "Count of the merge request reads that ended; the watch redraws when it changes.")

(defconst me/spec-cockpit--mr-script
  "set -o pipefail
case \"$(git remote get-url origin 2> /dev/null)\" in *gitlab*) ;; *) exit 0 ;; esac
b=\"$1\"
echo \"unpushed=$(git rev-list --count \"refs/heads/$b\" --not --remotes 2> /dev/null || echo -1)\"
q=\"projects/:id/merge_requests?source_branch=$(jq -rn --arg b \"$b\" '$b|@uri')&order_by=updated_at&per_page=1\"
mr=\"$(glab api \"$q\" 2> /dev/null | jq -c '.[0] // empty')\" || exit 1
[ -n \"$mr\" ] || exit 0
if [ \"$(jq -r .state <<< \"$mr\")\" = opened ]; then
  mr=\"$(glab api \"projects/:id/merge_requests/$(jq -r .iid <<< \"$mr\")\" 2> /dev/null)\" || exit 1
fi
jq -c '{iid, state, draft, url: .web_url, notes: .user_notes_count, merge: .detailed_merge_status, pipeline: .head_pipeline.status}' <<< \"$mr\""
  "Bash script that reads the merge request of branch $1, run in its worktree.
It prints nothing when the remote is not on GitLab.  Else it prints
unpushed=N, the commits of the branch that are on no remote (-1 without
the branch), then the newest merge request of the branch as one JSON line
when there is one.  GitLab's list leaves out the pipeline, so an open
merge request is read again by its number.  A failed glab call exits 1.")

(defun me/spec-cockpit--mr-parse (output)
  "Return what OUTPUT of `me/spec-cockpit--mr-script' says, nil when empty.
The plist holds :unpushed, the local commits on no remote (nil when the
branch is missing), and :mr, the merge request as a plist (:iid :state
:draft :url :notes :merge :pipeline), nil when the branch has none."
  (when (string-match "^unpushed=\\(-?[0-9]+\\)$" output)
    (let ((unpushed (string-to-number (match-string 1 output)))
          (json (seq-find (lambda (line) (string-prefix-p "{" line)) (split-string output "\n" t))))
      (list :unpushed (and (>= unpushed 0) unpushed)
            :mr (and json (ignore-errors
                            (json-parse-string json :object-type 'plist
                                               :null-object nil :false-object nil)))))))

(defun me/spec-cockpit--mr (target)
  "Return what is known of the merge request of TARGET, a (DIR . BRANCH).
A plist from `me/spec-cockpit--mr-parse'; nil before the first read ends,
for a remote that is not on GitLab, or when DIR is gone.  A read older
than `me/spec-cockpit-mr-interval' seconds starts a new one in the
background (glab, about a second); when it ends the watch redraws."
  (let ((entry (gethash target me/spec-cockpit--mrs))
        (dir (car target)))
    (when (and dir (cdr target) (file-directory-p dir)
               (or (null entry)
                   (> (float-time (time-since (car entry))) me/spec-cockpit-mr-interval)))
      (puthash target (cons (current-time) (cdr entry)) me/spec-cockpit--mrs)
      (let ((default-directory (file-name-as-directory dir))
            (buffer (generate-new-buffer " *me-spec-mr*" t)))
        (make-process
         :name "me-spec-mr" :buffer buffer :noquery t :connection-type 'pipe
         :command (list "bash" "-c" me/spec-cockpit--mr-script "bash" (cdr target))
         :sentinel (lambda (process _event)
                     (unless (process-live-p process)
                       (when (zerop (process-exit-status process)) ;. a failed read keeps what was known
                         (puthash target
                                  (cons (car (gethash target me/spec-cockpit--mrs))
                                        (me/spec-cockpit--mr-parse
                                         (with-current-buffer buffer (buffer-string))))
                                  me/spec-cockpit--mrs)
                         (setq me/spec-cockpit--mr-tick (1+ me/spec-cockpit--mr-tick)))
                       (kill-buffer buffer))))))
    (cdr entry)))

(defun me/spec-cockpit--mr-pending-p (data)
  "Return non-nil when DATA, from `me/spec-cockpit--mr', still waits for you.
That is commits not pushed, a branch without a merge request, or an open
merge request; nil when nothing is known."
  (let ((unpushed (plist-get data :unpushed))
        (mr (plist-get data :mr)))
    (or (and unpushed (> unpushed 0))
        (and unpushed (null mr))
        (equal (plist-get mr :state) "opened"))))

(defun me/spec-cockpit--mr-text (data)
  "Return the merge request row of DATA from `me/spec-cockpit--mr', or nil."
  (when data
    (let* ((mr (plist-get data :mr))
           (state (plist-get mr :state))
           (merge (plist-get mr :merge))
           (pipeline (plist-get mr :pipeline))
           (unpushed (plist-get data :unpushed))
           (parts
            (if (not mr)
                (list (me/spec-cockpit--face "sem MR" 'warning))
              (list (me/spec-cockpit--face
                     (format "MR !%s %s" (plist-get mr :iid)
                             (cond ((and (equal state "opened") (plist-get mr :draft)) "rascunho")
                                   ((equal state "opened") "aberto")
                                   ((equal state "merged") "mergeado")
                                   ((equal state "closed") "fechado")
                                   (t state)))
                     (pcase state ("merged" 'success) ("opened" 'font-lock-keyword-face) (_ 'shadow)))
                    (and pipeline (equal state "opened")
                         (me/spec-cockpit--face (concat "pipeline " pipeline)
                                                (pcase pipeline ("success" 'success) ("failed" 'error) (_ 'shadow))))
                    (and merge (equal state "opened")
                         (if (equal merge "mergeable")
                             (me/spec-cockpit--face "pronto para merge" 'success)
                           (me/spec-cockpit--face (string-replace "_" " " merge) 'warning)))
                    (and (plist-get mr :notes) (> (plist-get mr :notes) 0)
                         (me/spec-cockpit--face (format "%d notas" (plist-get mr :notes)) 'shadow))))))
      (when (and unpushed (> unpushed 0))
        (setq parts (append parts (list (me/spec-cockpit--face
                                         (format "%d commit%s sem push" unpushed (if (= unpushed 1) "" "s"))
                                         'warning)))))
      (string-join (delq nil parts) (me/spec-cockpit--face " · " 'shadow)))))

(defun me/spec-cockpit--insert-mr (target)
  "Insert the merge request row of TARGET, a (DIR . BRANCH), when known.
\\`x o' opens the merge request, \\`x P' asks a session to push and open it."
  (when-let* ((target)
              (text (me/spec-cockpit--mr-text (me/spec-cockpit--mr target))))
    (magit-insert-section (mr target)
      (insert "      " (me/panel-icon (alist-get 'merge-request me/panel-type-icons) 'shadow)
              (me/spec-cockpit--fit text 8) "\n"))))

;;; Buffer

(defconst me/spec-cockpit-buffer-name "*OpenSpec Cockpit*"
  "Name of the cockpit buffer.")

(defvar me/spec-cockpit-sprint-days 14 ;> length of the sprint window `/ s' opens when given no number
  "Days ahead that `me/spec-cockpit-sprint' shows when called without a number.")

(defvar-local me/spec-cockpit--sprint-end nil
  "Time up to which Deliveries are shown, or nil to show them all.
Set by `me/spec-cockpit-sprint'; kept across `g'.")

(defvar-local me/spec-cockpit--features nil
  "Every feature plist of the last draw, from `me/spec-cockpit--feature-data'.
The merge request keys read the branches of features and changes from it.")

(defvar-local me/spec-cockpit--scope nil
  "Scope of the buffer the cockpit was opened from.
It is the plist `me/spec--scope' returns; every refresh uses it to put
the current worktree's feature and changes first.")

(defun me/spec-cockpit--status-text (status)
  "Return STATUS of `me/spec-cockpit--status' in the words of the panel.
Only for drawing: the code compares the raw STATUS.  A stop reason with
no translation is shown as written."
  (cond ((cdr (assoc status '(("running" . "rodando")
                              ("no state" . "sem estado")
                              ("stopped: goal-met" . "meta atingida")
                              ("stopped: needs-user" . "precisa de você")
                              ("stopped: built-interactively" . "feita em sessão")))))
        ((string-match-p "\\`stopped: autopilot:.*:review-cap\\'" status) "limite de revisões")
        ((string-prefix-p "stopped: " status) (concat "parada: " (substring status 9)))
        ((string-prefix-p "phase " status) (concat "fase " (substring status 6)))
        (t status)))

(defun me/spec-cockpit--order (first all)
  "Return the names in ALL with those of FIRST that are in ALL put first.
The order inside each group is kept."
  (append (seq-filter (lambda (name) (member name all)) first)
          (seq-remove (lambda (name) (member name first)) all)))

;;; Drawing

;; The look follows the dashboard and the board of me-dashboard: the title
;; and the totals in the header line, section headings and names in the
;; faces of me-panel-look with their count, IDs in the constant colour, and
;; progress drawn as SVG bars, in the colours of me-panel-look, that start
;; at one column whatever the name's width.

(defconst me/spec-cockpit-bar-column 62
  "Text column where every progress bar starts in a wide window.")

(defvar-local me/spec-cockpit--focus nil
  "Non-nil while the cockpit shows only what waits for the user (`/ F').")

(defvar-local me/spec-cockpit--marked nil
  "Names of the changes marked with `m' for `x A'.")

(defvar me/spec-cockpit--draw-width nil
  "Width of the cockpit window during a redraw, measured once.")

(defun me/spec-cockpit--width ()
  "Return the characters per line of the cockpit's window, or 120."
  (or me/spec-cockpit--draw-width (me/panel-columns)))

(defun me/spec-cockpit--bar-column ()
  "Return the column of the bars: `me/spec-cockpit-bar-column', less if narrow.
The bar and its count need 22 columns at the right."
  (max 30 (min me/spec-cockpit-bar-column (- (me/spec-cockpit--width) 22))))

(declare-function svg-create "svg" (width height &rest args))
(declare-function svg-rectangle "svg" (svg x y width height &rest args))
(declare-function org-get-todo-face "org" (kwd))

(defun me/spec-cockpit--face (text face)
  "Return TEXT in FACE; `font-lock-face' too, for the section buffer."
  (propertize text 'face face 'font-lock-face face))

(defun me/spec-cockpit--bar (done total color &optional width)
  "Return a bar of DONE out of TOTAL filled in COLOR, WIDTH px wide (120).
Without SVG support the bar is drawn with block characters, one for
each 12 px of WIDTH."
  (let ((fraction (if (> total 0) (min 1.0 (/ (float done) total)) 0.0))
        (width (or width 120)))
    (if (not (image-type-available-p 'svg))
        (let* ((cells (/ width 12))
               (n (round (* cells fraction))))
          (concat (make-string n ?▰) (make-string (- cells n) ?▱)))
      (require 'svg)
      (let ((svg (svg-create width 10))
            (track (if (eq (frame-parameter nil 'background-mode) 'dark) "#2a2a2a" "#e0e0e0")))
        (svg-rectangle svg 0 0 width 10 :rx 5 :fill track)
        (when (> fraction 0)
          (svg-rectangle svg 0 0 (max (* fraction width) 10) 10 :rx 5 :fill color))
        (me/panel-image svg)))))

(defun me/spec-cockpit--row (indent title face done total color &optional tail)
  "Return a row: TITLE in FACE after INDENT spaces, then a bar and DONE/TOTAL.
The bar of COLOR starts at `me/spec-cockpit-bar-column'; TAIL follows."
  (concat (make-string indent ?\s)
          (me/spec-cockpit--face
           (me/panel-fit title (- (me/spec-cockpit--bar-column) indent 2))
           face)
          (me/panel-align (me/spec-cockpit--bar-column))
          (me/spec-cockpit--bar done total color)
          (format " %3d/%-3d" done total)
          (if tail (concat "  " tail) "")))

(defun me/spec-cockpit--fit (text indent)
  "Return TEXT cut with an ellipsis to fit the window after INDENT columns.
The whole TEXT stays in the tooltip and the echo area (`me/panel-fit')."
  (me/panel-fit text (- (me/spec-cockpit--width) indent 1)))

(defvar me/spec-cockpit-icons ;> Nerd Font character of each section heading, by the start of its title
  '(("Execuções" . ?\U000f040d) ;. nf-md-play_circle_outline
    ("Agentes" . ?\U000f06a9) ;. nf-md-robot
    ("Entregas" . ?\U000f053e) ;. nf-md-truck_delivery
    ("Features" . ?\U000f08c9) ;. nf-md-bullseye_arrow
    ("Paradas" . ?\U000f04b2) ;. nf-md-sleep
    ("Concluídas" . ?\U000f012d) ;. nf-md-check_all
    ("Changes" . ?\U000f062c) ;. nf-md-source_branch
    ("Esperam você" . ?\U000f0b56) ;. nf-md-account_clock
    ("Completas" . ?\U000f174d)) ;. nf-md-archive_check
  "Icon of each section heading: an alist of (TITLE-PREFIX . CHARACTER).")

(defun me/spec-cockpit--heading (title count &optional note)
  "Insert the heading of a section: TITLE, then COUNT and NOTE in shadow.
TITLE gets its icon of `me/spec-cockpit-icons' where one can be drawn."
  (magit-insert-heading
    (concat (me/spec-cockpit--face
             (concat (me/panel-icon (cdr (seq-find (lambda (pair) (string-prefix-p (car pair) title))
                                                   me/spec-cockpit-icons)))
                     title)
             'me/panel-section)
            (me/spec-cockpit--face (format "  %d" count) 'shadow)
            (if note (me/spec-cockpit--face (concat "  " note) 'shadow) ""))))

(defun me/spec-cockpit--id (id)
  "Return the item ID in the constant face, padded to five columns."
  (me/spec-cockpit--face (format "%-5s" id) 'font-lock-constant-face))

(defun me/spec-cockpit--org-title (title)
  "Return the Org heading TITLE with its keyword in the keyword's face."
  (if (and (string-match "\\`\\([A-Z]+\\) \\(.*\\)\\'" title)
           (fboundp 'org-get-todo-face))
      (concat (me/spec-cockpit--face (match-string 1 title)
                                     (or (org-get-todo-face (match-string 1 title)) 'org-todo))
              " " (match-string 2 title))
    title))

(defun me/spec-cockpit--mark-task (start title marker)
  "Note on the row from START that it is the Org task TITLE at MARKER.
The task keys read it: the title as drawn here tells a heading that moved."
  (when (markerp marker)
    (put-text-property start (point) 'me/spec-cockpit-task (cons title marker))))

(defun me/spec-cockpit--tasks-at-point ()
  "Return the Org tasks at point, for the shared task keys.
That is the one of an Org task row, or all those of a delivery."
  (when-let* ((section (magit-current-section)))
    (delq nil
          (mapcar (lambda (row)
                    (and (eq (oref row type) 'orgtask)
                         (get-text-property (oref row start) 'me/spec-cockpit-task)))
                  (if (eq (oref section type) 'delivery)
                      (oref section children)
                    (list section))))))

(defun me/spec-cockpit--days (time)
  "Return \"MM-DD · faltam Nd\" or \"MM-DD · Nd atrasado\" for TIME, and its face."
  (let ((days (- (time-to-days time) (time-to-days nil))))
    (cons (format "%s · %s" (format-time-string "%m-%d" time)
                  (cond ((< days 0) (format "%dd atrasado" (- days)))
                        ((= days 0) "hoje")
                        (t (format "faltam %dd" days))))
          (cond ((< days 0) 'error) ((<= days 3) 'warning) (t 'shadow)))))

;;; Marks

(defun me/spec-cockpit--row-task ()
  "Return the Org task of the row at point, as a list, or nil.
Only its own row: a delivery offers its tasks to the task keys, but \\`m'
on its heading marks the change."
  (when-let* ((section (magit-current-section))
              ((eq (oref section type) 'orgtask))
              (task (get-text-property (oref section start) 'me/spec-cockpit-task)))
    (list task)))

;;; Scope

;; The company or context of each item (`me/panel-scope').  Scopes are read
;; from every heading and feature, shown or not, so the scope of an item never
;; depends on the one that is active.

(defun me/spec-cockpit--change-scope (name linked features) ;> the first rule that answers: linked heading, worktree, name
  "Return the scope of the change NAME.
The first rule that gives one decides: the scope of the first heading
that links it in LINKED, the result of `me/spec-org-linked'; its
worktree, from FEATURES or `x w', under `me/panel-scope-paths'; its name
in `me/panel-scope-change-patterns'; else `me/panel-scope-default'."
  (or (when-let* ((marker (cdr (cadr (assoc name linked)))))
        (org-with-point-at marker (me/panel-scope-of-heading)))
      (me/panel-scope-of-path (car (me/spec-cockpit--change-target name features)))
      (cdr (seq-find (lambda (entry) (string-match-p (car entry) name))
                     me/panel-scope-change-patterns))
      me/panel-scope-default))

(defun me/spec-cockpit--feature-scope (feature linked features)
  "Return the scope of FEATURE, a plist of `me/spec-cockpit--feature-data'.
It is the scope of its worktree under `me/panel-scope-paths', else that
of the first of its changes with a scope other than the default, else
`me/panel-scope-default'.  LINKED and FEATURES are those of
`me/spec-cockpit--change-scope'."
  (or (me/panel-scope-of-path (car (plist-get feature :target)))
      (seq-some (lambda (change)
                  (let ((scope (me/spec-cockpit--change-scope change linked features)))
                    (and (not (equal scope me/panel-scope-default)) scope)))
                (plist-get feature :changes))
      me/panel-scope-default))

(defun me/spec-cockpit--run-scope (run linked features)
  "Return the scope of RUN, a step of `me/spec-runs'.
It is the scope of its feature among FEATURES, else of its change.
LINKED is that of `me/spec-cockpit--change-scope'."
  (let ((feature (seq-find (lambda (data) (equal (plist-get data :name) (plist-get run :feature)))
                           features))
        (change (plist-get run :change)))
    (cond (feature (me/spec-cockpit--feature-scope feature linked features))
          (change (me/spec-cockpit--change-scope change linked features))
          (t me/panel-scope-default))))

(defun me/spec-cockpit--agent-scope (agent)
  "Return the scope of AGENT, a plist of `me/spec-agents': that of its directory."
  (or (me/panel-scope-of-path (plist-get agent :dir)) me/panel-scope-default))

(defun me/spec-cockpit--in-scope (scope-of items)
  "Return those of ITEMS to show: SCOPE-OF gives the scope of each.
Without an active scope return ITEMS and call nothing."
  (if me/panel-scope
      (seq-filter (lambda (item) (me/panel-scope-p (funcall scope-of item))) items)
    items))

(defun me/spec-cockpit--heading-shown-p (marker)
  "Return non-nil when the Org heading at MARKER is of a shown scope."
  (me/panel-scope-p (org-with-point-at marker (me/panel-scope-of-heading))))

;;; Sections

(defun me/spec-cockpit--goal-target (info) ;> where the merge request of a feature comes from
  "Return the (WORKTREE . BRANCH) of INFO, a result of `me/spec--goal', or nil."
  (and (plist-get info :worktree) (plist-get info :branch)
       (cons (plist-get info :worktree) (plist-get info :branch))))

(defun me/spec-cockpit--feature-names (store)
  "Return the names of the features of STORE, not the ones starting with _."
  (seq-remove (lambda (name) (string-prefix-p "_" name))
              (me/spec--subdirs (expand-file-name "features" store))))

(defun me/spec-cockpit--change-names (store)
  "Return the names of the changes of STORE, the archive left out."
  (seq-remove (lambda (name) (equal name "archive"))
              (me/spec--subdirs (expand-file-name "changes" store))))

(defun me/spec-cockpit-waiting () ;> what the header counts, for the day panel: no report, git or process is read
  "Return (:questions ITEMS :changes ITEMS), what of the store waits for the user.
The questions are the items of `me/spec-cockpit--pending' of the features
of the active `me/panel-scope'; the changes are those of that scope whose
open tasks are all of the user, each (:change NAME :open ITEMS)."
  (let* ((store (me/spec--store))
         (features (mapcar (lambda (name)
                             (let* ((dir (expand-file-name (concat "features/" name) store))
                                    (info (me/spec--goal (expand-file-name "goal.md" dir))))
                               (list :name name :dir dir
                                     :target (me/spec-cockpit--goal-target info)
                                     :changes (plist-get info :changes))))
                           (me/spec-cockpit--feature-names store)))
         (linked (and me/panel-scope (me/spec-org-linked))) ;. only a scope asks for it
         (shown (me/spec-cockpit--in-scope
                 (lambda (feature) (me/spec-cockpit--feature-scope feature linked features))
                 features))
         (changes (me/spec-cockpit--in-scope
                   (lambda (name) (me/spec-cockpit--change-scope name linked features))
                   (me/spec-cockpit--change-names store))))
    (list :questions (mapcan (lambda (feature)
                               (me/spec-cockpit--pending (plist-get feature :dir)
                                                         (plist-get feature :name)))
                             shown)
          :changes (delq nil (mapcar (lambda (name)
                                       (let ((tasks (me/spec-cockpit--tasks
                                                     (expand-file-name (concat "changes/" name) store)
                                                     name)))
                                         (and (me/spec-cockpit--only-yours-p tasks)
                                              (list :change name :open (plist-get tasks :open)))))
                                     changes)))))

(defun me/spec-cockpit--feature-data (name dir running)
  "Return the plist of feature NAME read from DIR.
RUNNING is the list of the features whose supervisor unit is active.
:target is the (WORKTREE . BRANCH) of goal.md, where the merge request
comes from, and :changes the changes goal.md lists."
  (let* ((state (me/spec-cockpit--state dir))
         (info (me/spec--goal (expand-file-name "goal.md" dir)))
         (running-p (member name running))
         (reports (me/spec-cockpit--round dir state))
         (round-time (file-attribute-modification-time ;. the plan phase writes rounds/NN.md when the round starts
                      (file-attributes (expand-file-name
                                        (format "rounds/%s.md" (cdr (assoc "round" state))) dir))))
         (live (and running-p (me/spec-cockpit--live state reports))))
    (list :name name
          :target (me/spec-cockpit--goal-target info)
          :changes (plist-get info :changes)
          :goal (me/spec-cockpit--goal dir)
          :pending (me/spec-cockpit--pending dir name)
          :status (me/spec-cockpit--status state running-p)
          :round (cdr (assoc "round" state))
          :live (if-let* ((change (plist-get live :change))
                          (change-dir (me/spec-org--change-dir change)))
                    (append live (list :tasks (me/spec-cockpit--tasks change-dir change)))
                  live)
          :reports (seq-keep (lambda (entry) ;. a change counts once its report exists or its design logged a decision
                               (let ((decisions (me/spec-cockpit--decisions (car entry) round-time)))
                                 (when (or (cdr entry) decisions)
                                   (list :change (car entry) :report (cdr entry)
                                         :decisions decisions :running (and running-p t)))))
                             reports))))

(defun me/spec-cockpit--user-task-p (item)
  "Return non-nil when the open task ITEM waits for the user, not for an agent."
  (string-match-p "\\`\\(?:\\[ \\] \\)?(user) " (plist-get item :title)))

(defun me/spec-cockpit--only-yours-p (tasks) ;> the agents are done: every open task waits for the user
  "Return non-nil when TASKS has open tasks and all of them wait for the user.
TASKS is a plist of `me/spec-cockpit--tasks'."
  (when-let* ((open (plist-get tasks :open)))
    (seq-every-p #'me/spec-cockpit--user-task-p open)))

(defun me/spec-cockpit--report-open-p (entry)
  "Return non-nil when the autopilot stopped or left something unfixed in ENTRY.
ENTRY is a plist of `me/spec-cockpit--feature-data' :reports."
  (let ((report (plist-get entry :report)))
    (or (plist-get report :open) (plist-get report :outside)
        (equal (plist-get report :result) "stop"))))

(defun me/spec-cockpit--waits-p (feature)
  "Return non-nil when FEATURE has something that waits for the user.
That is a question, an autopilot report with something unfixed, a push
or an open merge request."
  (or (plist-get feature :pending)
      (seq-some #'me/spec-cockpit--report-open-p (plist-get feature :reports))
      (me/spec-cockpit--mr-pending-p (me/spec-cockpit--mr (plist-get feature :target)))))

(defconst me/spec-cockpit--status-width 24
  "Columns of the status in a feature line, the space after it included.")

(defun me/spec-cockpit--status-column ()
  "Return the column of the status of the feature lines.
The bar column, or less where the status and the counts after it, 62
columns, would not fit."
  (max 30 (min (me/spec-cockpit--bar-column) (- (me/spec-cockpit--width) 62))))

(defun me/spec-cockpit--counts (questions goals round)
  "Return the counts of a feature line: QUESTIONS, open GOALS and ROUND.
ROUND is the text of the state file.  A zero count is left out."
  (let ((round (string-to-number (or round ""))))
    (string-join
     (delq nil (list (and (> questions 0)
                          (format "%d pergunta%s" questions (if (= questions 1) "" "s")))
                     (and (> goals 0)
                          (format "%d objetivo%s" goals (if (= goals 1) "" "s")))
                     (and (> round 0) (format "rodada %d" round))))
     " · ")))

(defun me/spec-cockpit--insert-feature (feature hide)
  "Insert the section of FEATURE, a plist from `me/spec-cockpit--feature-data'.
The section starts collapsed when HIDE is non-nil.  In the focus view
\(`me/spec-cockpit-focus') the open goal items, the autopilot reports
with nothing unfixed and the deferred candidates are left out: they do
not wait for the user."
  (let* ((name (plist-get feature :name))
         (goal (plist-get feature :goal))
         (pending (plist-get feature :pending))
         (status (plist-get feature :status))
         (round (plist-get feature :round))
         (live (plist-get feature :live)))
    (magit-insert-section (feature name hide)
      (let ((column (me/spec-cockpit--status-column))
            (counts (me/spec-cockpit--counts (length pending) (length (plist-get goal :open)) round)))
        (magit-insert-heading
          (concat "  " (me/spec-cockpit--face (me/panel-fit name (- column 4)) 'me/panel-name)
                  (me/panel-align column)
                  (me/panel-fit
                   (cond (live ;. the phase the round is in, and which change of it runs
                          (me/spec-cockpit--face
                           (concat "▶ " (plist-get live :phase)
                                   (if (plist-get live :index)
                                       (format " %d/%d" (plist-get live :index) (plist-get live :count))
                                     ""))
                           'success))
                         ((equal status "running")
                          (me/spec-cockpit--face (concat "▶ " (me/spec-cockpit--status-text status)) 'success))
                         ((string-prefix-p "stopped" status)
                          (me/spec-cockpit--face
                           (concat "■ " (me/spec-cockpit--status-text status))
                           (if (member status '("stopped: goal-met" "stopped: built-interactively"))
                               'shadow ;. the work is over: nothing in the state asks for the user
                             'warning)))
                         (t (me/spec-cockpit--face (me/spec-cockpit--status-text status) 'shadow)))
                   (- me/spec-cockpit--status-width 2))
                  (if (string-empty-p counts)
                      ""
                    (let ((at (+ column me/spec-cockpit--status-width)))
                      (concat (me/panel-align at)
                              (me/spec-cockpit--face
                               (me/panel-fit counts (- (me/spec-cockpit--width) at 1))
                               'shadow)))))))
      (when-let* ((change (plist-get live :change))
                  (tasks (plist-get live :tasks)))
        (magit-insert-section (change change) ;. RET, a, d and w work on it as on any change
          (insert (me/spec-cockpit--row 6 (concat "▶ " change) 'success
                                        (plist-get tasks :done) (plist-get tasks :total)
                                        (alist-get 'plan me/panel-colors))
                  "\n")))
      (me/spec-cockpit--insert-mr (plist-get feature :target))
      (dolist (item (and (not me/spec-cockpit--focus) (plist-get goal :open)))
        (magit-insert-section (goal (cons name (plist-get item :id)))
          (insert "      " (me/spec-cockpit--id (plist-get item :id)) " "
                  (me/spec-cockpit--fit (plist-get item :title) 12) "\n")))
      (dolist (item pending)
        (magit-insert-section (question item)
          (insert "      " (me/panel-icon (alist-get 'question me/panel-type-icons) 'shadow)
                  (me/spec-cockpit--id (plist-get item :id)) " "
                  (me/spec-cockpit--fit (plist-get item :title) 22)
                  (if (plist-get item :review) ;. decided by the supervisor, not yet reviewed by the user
                      (concat "  "
                              (me/panel-badge
                               (if (> (plist-get item :reviews) 1) ;. a round block: y takes them one by one
                                   (format "revisar %d" (plist-get item :reviews))
                                 "revisar")
                               'warning))
                    "")
                  "\n")))
      (mapc #'me/spec-cockpit--insert-report
            (if me/spec-cockpit--focus
                (seq-filter #'me/spec-cockpit--report-open-p (plist-get feature :reports))
              (plist-get feature :reports)))
      (when-let* ((deferred (and (not me/spec-cockpit--focus) (plist-get goal :deferred))))
        (magit-insert-section (deferred-list name t) ;. folded: candidates wait for a propose text, not for today
          (magit-insert-heading
            (me/spec-cockpit--face (format "      adiados  %d" (length deferred)) 'shadow))
          (dolist (item deferred)
            (magit-insert-section (deferred (list name (plist-get item :id) (plist-get item :title)))
              (insert "        " (me/spec-cockpit--face
                                  (me/spec-cockpit--fit
                                   (format "%-5s %s" (plist-get item :id) (plist-get item :title))
                                   8)
                                  'shadow)
                      "\n"))))))))

(defun me/spec-cockpit--insert-report (entry)
  "Insert what the autopilot left for you in one change of the last round.
ENTRY is a plist of `me/spec-cockpit--feature-data' :reports: the
heading gives the result and counts, the body lists the open
questions (?), the findings outside the diff (↗) and the decisions
taken without you (◇).  It starts folded when nothing is unfixed and
the run did not stop."
  (let* ((report (plist-get entry :report))
         (result (plist-get report :result))
         (open (plist-get report :open))
         (outside (plist-get report :outside))
         (decisions (plist-get entry :decisions))
         (design (expand-file-name "design.md" (me/spec-org--change-dir (plist-get entry :change)))))
    (magit-insert-section (report entry (not (me/spec-cockpit--report-open-p entry)))
      (magit-insert-heading
        (concat "      " (me/spec-cockpit--face "autopilot" 'shadow) " "
                (me/spec-cockpit--face
                 (me/panel-fit (plist-get entry :change) (- (me/spec-cockpit--bar-column) 18))
                 'default)
                (me/panel-align (me/spec-cockpit--bar-column))
                (pcase result
                  ("clean" (me/spec-cockpit--face "✓ limpo" 'success))
                  ("stop" (me/spec-cockpit--face (concat "■ " (plist-get report :reason)) 'warning))
                  (_ (cond ((not report) (me/spec-cockpit--face "não rodou" 'shadow))
                           ((plist-get entry :running) (me/spec-cockpit--face "◐ rodando" 'shadow))
                           (t (me/spec-cockpit--face "■ sem resultado" 'warning))))) ;. the run died before the autopilot closed its report
                (me/spec-cockpit--face
                 (format "  abertos %d · fora %d · decisões %d"
                         (length open) (length outside) (length decisions))
                 'shadow)))
      (dolist (item (append (mapcar (lambda (text) (list "?" text 'warning)) open)
                            (mapcar (lambda (text) (list "↗" text 'shadow)) outside)))
        (magit-insert-section (report-item (plist-get report :file))
          (insert "        " (me/spec-cockpit--face (car item) (nth 2 item)) " "
                  (me/spec-cockpit--fit (nth 1 item) 10) "\n")))
      (dolist (text decisions)
        (magit-insert-section (decision design)
          (insert "        " (me/spec-cockpit--face "◇" 'font-lock-constant-face) " "
                  (me/spec-cockpit--fit text 10) "\n"))))))

(defun me/spec-cockpit--insert-change (name tasks hide &optional org-tasks)
  "Insert the section of change NAME with TASKS from `me/spec-cockpit--tasks'.
The section starts collapsed when HIDE is non-nil.  ORG-TASKS is the
list of (TITLE . MARKER) of the Org headings linked to the change.  In
the focus view only the tasks that wait for the user are listed."
  (let* ((done (plist-get tasks :done))
         (total (plist-get tasks :total))
         (complete (and (> total 0) (= done total))))
    (magit-insert-section (change name hide)
      (magit-insert-heading
        (let ((row (me/spec-cockpit--row 2 (concat (me/panel-icon (alist-get 'change me/panel-type-icons)) name)
                                         (if complete 'shadow 'default) done total
                                         (alist-get (if complete 'done 'plan) me/panel-colors))))
          (if (member name me/spec-cockpit--marked) ;. marked with m, for x A
              (concat (me/spec-cockpit--face "*" 'warning) (substring row 1))
            row)))
      (dolist (item (if me/spec-cockpit--focus
                        (seq-filter #'me/spec-cockpit--user-task-p (plist-get tasks :open))
                      (plist-get tasks :open)))
        (let ((title (me/spec-cockpit--fit (string-remove-prefix "[ ] " (plist-get item :title)) 12)))
          (magit-insert-section (task item)
            (insert "      " (me/spec-cockpit--id (plist-get item :id)) " "
                    (if (string-prefix-p "(user) " title) ;. waits for the user, not for an agent
                        (concat (me/panel-badge "você" 'warning) " "
                                (substring title 7))
                      title)
                    "\n"))))
      (dolist (task org-tasks)
        (magit-insert-section (orgtask (cdr task))
          (let ((start (point)))
            (insert "      " (me/spec-cockpit--face "org  " 'shadow) " "
                    (me/spec-cockpit--org-title (car task)) "\n")
            (me/spec-cockpit--mark-task start (car task) (cdr task))))))))

(defun me/spec-cockpit--insert-delivery (delivery &optional target)
  "Insert the section of DELIVERY, a plist from `me/spec-org-deliveries'.
The heading shows the change, its task progress and its nearest due
date, in the error face when that date has passed; the body lists the
merge request of TARGET, the change's (DIR . BRANCH), and the open
linked Org tasks with their dates."
  (let* ((progress (or (plist-get delivery :progress) '(0 . 0)))
         (due (plist-get delivery :due))
         (days (and due (me/spec-cockpit--days due))))
    (magit-insert-section (delivery (plist-get delivery :change))
      (magit-insert-heading
        (me/spec-cockpit--row 2 (concat (me/panel-icon (alist-get 'change me/panel-type-icons)) (plist-get delivery :change)) 'default
                              (car progress) (cdr progress)
                              (alist-get (cond ((and (> (cdr progress) 0) (= (car progress) (cdr progress))) 'done)
                                               ((eq (cdr days) 'error) 'late)
                                               ((eq (cdr days) 'warning) 'wait)
                                               (t 'plan))
                                         me/panel-colors)
                              (if days (me/spec-cockpit--face (car days) (cdr days))
                                (me/spec-cockpit--face "sem prazo" 'shadow))))
      (me/spec-cockpit--insert-mr target)
      (dolist (task (plist-get delivery :tasks))
        (magit-insert-section (orgtask (plist-get task :marker))
          (let ((start (point)))
            (insert "      "
                    (let ((title (me/spec-cockpit--org-title (plist-get task :title))))
                      (if (plist-get task :due) ; the title stops short of the date column
                          (me/panel-fit title (- (me/spec-cockpit--bar-column) 8))
                        title))
                    (if-let* ((d (plist-get task :due)))
                        (concat (me/panel-align (me/spec-cockpit--bar-column))
                                (me/spec-cockpit--face (format-time-string "%m-%d" d) 'shadow))
                      "")
                    "\n")
            (me/spec-cockpit--mark-task start (plist-get task :title) (plist-get task :marker))))))))

(defun me/spec-cockpit--insert-agent (agent)
  "Insert the row of AGENT, a plist from `me/spec-agents'."
  (let* ((state (plist-get agent :state))
         (word (format "%-8s" (alist-get (or state 'idle) me/spec-agents--state-words "livre"))))
    (magit-insert-section (agent (plist-get agent :buffer))
      (insert "  " (me/panel-icon (alist-get 'agent me/panel-type-icons))
              (pcase state
                ('waiting (me/spec-cockpit--face (concat "● " word) 'warning))
                ('finished (me/spec-cockpit--face (concat "✓ " word) 'success))
                ('busy (me/spec-cockpit--face (concat "◐ " word) 'font-lock-keyword-face))
                (_ (me/spec-cockpit--face (concat "○ " word) 'shadow)))
              "  " (me/spec-cockpit--face
                    (me/panel-fit (plist-get agent :name) (- (me/spec-cockpit--bar-column) 16))
                    'bold)
              (me/panel-align (me/spec-cockpit--bar-column))
              (if-let* ((context (plist-get agent :context))
                        (percent (/ (* 100 (car context)) (max 1 (cdr context)))))
                  (concat
                   (me/spec-cockpit--bar ;. gauge of the context window: blue, amber from 75 %, red from 90 %
                    (car context) (cdr context)
                    (cdr (assq (cond ((>= percent 90) 'late) ((>= percent 75) 'wait) (t 'plan))
                               me/panel-colors))
                    60)
                   (me/panel-align (+ (me/spec-cockpit--bar-column) 7)) ;. the text starts at a column, whatever the width the gauge is drawn with
                   (me/spec-cockpit--face
                    (format "%-14s" (format "%s/%s %d%%"
                                            (me/spec-cockpit--compact (car context))
                                            (me/spec-cockpit--compact (cdr context))
                                            percent))
                    (cond ((>= percent 90) 'error) ((>= percent 75) 'warning) (t 'shadow))))
                (concat (me/panel-align (+ (me/spec-cockpit--bar-column) 7))
                        (make-string 14 ?\s)))
              (me/spec-cockpit--face ;. model and effort of the session's last answer, from its session file
               (format "%-18s" (or (plist-get agent :model) ""))
               'shadow)
              (me/spec-cockpit--face
               (me/spec-cockpit--fit (abbreviate-file-name (plist-get agent :dir))
                                     (+ (me/spec-cockpit--bar-column) 39))
               'shadow)
              "\n"))
    (dolist (sub (plist-get agent :subagents)) ;. siblings of the session's row, so RET and marks tell them apart
      (me/spec-cockpit--insert-subagent (plist-get agent :buffer) sub))))

(defun me/spec-cockpit--insert-subagent (buffer sub)
  "Insert the row of SUB, a subagent of the session in BUFFER.
SUB is a plist of `me/spec-agents--subagents'.  The row gives its name,
indented under the session's, then its model, last tool call and time
running."
  (magit-insert-section (subagent (cons buffer (plist-get sub :id)))
    (let* ((indent (+ 18 (string-width (me/panel-icon (alist-get 'agent me/panel-type-icons))))) ;. 4 past the name of the session
           (ago (me/spec-cockpit--ago (plist-get sub :start))))
      (insert (make-string indent ?\s)
              (me/panel-fit (plist-get sub :name) (- (me/spec-cockpit--bar-column) indent 2))
              (me/panel-align (me/spec-cockpit--bar-column))
              (me/spec-cockpit--fit
               (concat (if-let* ((model (plist-get sub :model)))
                           (me/spec-cockpit--face (concat model " · ") 'shadow)
                         "")
                       (me/spec-cockpit--last-call sub (or (plist-get sub :tool) "iniciando")))
               (+ (me/spec-cockpit--bar-column) 2 (length ago)))
              "  " (me/spec-cockpit--face ago 'shadow)
              "\n"))))

(defun me/spec-cockpit--change-dir (change &optional cwd)
  "Return the directory of CHANGE: in the store, else under CWD, or nil.
CWD is where a run works; its openspec directory may be of another store."
  (or (me/spec-org--change-dir change)
      (and cwd
           (let ((dir (expand-file-name (concat "openspec/changes/" change) cwd)))
             (and (file-directory-p dir) dir)))))

(defun me/spec-cockpit--progress (run)
  "Return \"N/M tasks\" of the change the subagent of RUN applies, or nil.
The change is read from the store, else from the openspec directory
where the subagent works."
  (let* ((change (plist-get run :change))
         (dir (me/spec-cockpit--change-dir change (plist-get run :cwd))))
    (when dir
      (let ((tasks (me/spec-cockpit--tasks dir change)))
        (format "%d/%d tasks" (plist-get tasks :done) (plist-get tasks :total))))))

(defun me/spec-cockpit--ago (time)
  "Return the time since TIME in minutes: \"<1m\", \"12m\" or \"1h05m\"."
  (let ((minutes (floor (float-time (time-since time)) 60)))
    (cond ((< minutes 1) "<1m")
          ((< minutes 60) (format "%dm" minutes))
          (t (format "%dh%02dm" (/ minutes 60) (% minutes 60))))))

(defvar me/spec-cockpit-run-quiet 10 ;> minutes without a tool call after which a run's last call shows in orange
  "Minutes after which the last tool call of a run is shown as a warning.")

(defun me/spec-cockpit--last-call (run text)
  "Return TEXT, about the last tool call of RUN, in the face of its age."
  (let ((time (plist-get run :time)))
    (me/spec-cockpit--face
     text
     (if (and time (> (float-time (time-since time)) (* 60 me/spec-cockpit-run-quiet)))
         'warning 'shadow))))

(defun me/spec-cockpit--trail (kind)
  "Return the pipeline of the run step KIND with the step marked, or nil.
A supervisor step (`plan', `verify') gets the round: planning, the
autopilot round, verifying.  An autopilot step gets the loop of one
change: coding, evidence check, code review, triage; `fold', which
sends the change back to coding, comes first with the loop still to run.
The steps before KIND are checked and the ones after it are hollow."
  (let* ((label (lambda (step) (car (alist-get step me/spec-runs--steps))))
         (steps (cond ((memq kind '(plan verify))
                       `((plan . ,(funcall label 'plan)) (round . "rodada")
                         (verify . ,(funcall label 'verify))))
                      ((assq kind me/spec-runs--steps)
                       (mapcar (lambda (step) (cons step (funcall label step)))
                               (append (and (eq kind 'fold) '(fold))
                                       '(apply evidence review triage))))))
         (at (seq-position steps kind (lambda (step kind) (eq (car step) kind)))))
    (when at
      (let ((n -1))
        (mapconcat (lambda (step)
                     (setq n (1+ n))
                     (cond ((< n at) (concat (me/spec-cockpit--face "✓ " 'success)
                                             (me/spec-cockpit--face (cdr step) 'shadow)))
                           ((= n at) (me/spec-cockpit--face
                                      (concat (if (eq kind 'fold) "↺ " "◐ ") (cdr step))
                                      'font-lock-keyword-face))
                           (t (me/spec-cockpit--face (concat "○ " (cdr step)) 'shadow))))
                   steps (me/spec-cockpit--face " ─ " 'shadow))))))

(defun me/spec-cockpit--insert-run (run features)
  "Insert the three rows of RUN, a step from `me/spec-runs'.
The first gives the step, the change (or the feature of a supervisor
session), the model, effort and advisor, and the time in the step; the
second the next step, the last tool call and when it was made, and the
feature's round with the change's place in it, read from FEATURES, the
feature plists of the cockpit; the third the pipeline with the step
marked (`me/spec-cockpit--trail').  RET, a, d and w act on the change as on
any change; r, k and h on the feature when the run has no change.  A
subagent that applies a change has no next step nor pipeline, since
nothing starts them by itself: its second row gives the tasks done."
  (let* ((step (alist-get (plist-get run :kind) me/spec-runs--steps))
         (change (plist-get run :change))
         (feature (plist-get run :feature))
         (live (plist-get (seq-find (lambda (data) (equal (plist-get data :name) feature)) features)
                          :live))
         (round (plist-get (seq-find (lambda (data) (equal (plist-get data :name) feature)) features)
                           :round))
         (time (plist-get run :time))
         (subagent (plist-get run :subagent))
         (model (string-join (delq nil (list (plist-get run :model) (plist-get run :effort)
                                             (and (plist-get run :advisor)
                                                  (concat "advisor " (plist-get run :advisor)))))
                             " · ")))
    (magit-insert-section ((eval (if change 'change 'feature)) (or change feature))
      (insert "  " (me/panel-icon (alist-get 'run me/panel-type-icons) 'font-lock-keyword-face)
              (me/spec-cockpit--face (format "◐ %-14s" (car step)) 'font-lock-keyword-face)
              (me/spec-cockpit--face
               (me/panel-fit (or change feature "?") (- (me/spec-cockpit--bar-column) 19))
               'bold)
              (me/panel-align (me/spec-cockpit--bar-column))
              (let ((ago (me/spec-cockpit--ago (plist-get run :start))))
                (concat (me/spec-cockpit--face ;. a narrow window, or a big font, cuts the model and keeps the time
                         (me/spec-cockpit--fit model (+ (me/spec-cockpit--bar-column) 2 (length ago)))
                         'shadow)
                        "  " ago))
              "\n"
              "      "
              (me/spec-cockpit--fit
               (concat (if-let* ((text (if subagent
                                           (me/spec-cockpit--progress run)
                                         (concat "depois: " (cadr step)))))
                           (concat (me/spec-cockpit--face text 'shadow)
                                   (me/spec-cockpit--face " · " 'shadow))
                         "")
                       (cond ((not (plist-get run :tool))
                              (me/spec-cockpit--face (if (eq (plist-get run :kind) 'evidence)
                                                         "rodando o gate"
                                                       "iniciando")
                                                     'shadow))
                             (t (me/spec-cockpit--last-call
                                 run (format "último %s há %s" (plist-get run :tool)
                                             (if time (me/spec-cockpit--ago time) "?")))))
                       (if (and feature round) ;. a feature without a state file has no round to show
                           (me/spec-cockpit--face
                            (concat " · " (if change (concat feature " ") "")
                                    (if (eq (plist-get run :kind) 'plan) "depois da rodada " "rodada ") ;. the state names the last round written
                                    round
                                    (if (and change (plist-get live :index))
                                        (format " %d/%d" (plist-get live :index) (plist-get live :count))
                                      ""))
                            'shadow)
                         ""))
               6)
              "\n")
      (when-let* (((not subagent))
                  (trail (me/spec-cockpit--trail (plist-get run :kind))))
        (insert "      " (me/spec-cockpit--fit trail 6) "\n")))))

(defun me/spec-cockpit--compact (n)
  "Return the token count N as 950, 70k or 1m."
  (cond ((>= n 1000000) (format "%sm" (string-remove-suffix ".0" (format "%.1f" (/ n 1e6)))))
        ((>= n 1000) (format "%dk" (/ n 1000)))
        (t (number-to-string n))))

(defun me/spec-cockpit--insert (store scope running)
  "Insert the cockpit of the OpenSpec STORE in the current buffer.
SCOPE is the plist `me/spec--scope' returns and RUNNING the list of the
features whose supervisor unit is active.  The features and changes of
SCOPE come first and expanded, the others follow collapsed; when SCOPE
matched nothing every entry is collapsed.  A complete change outside
SCOPE goes to the Complete section, folded."
  (let* ((me/spec-cockpit--draw-width (me/spec-cockpit--width))
         (features-dir (expand-file-name "features" store))
         (changes-dir (expand-file-name "changes" store))
         (matched (plist-get scope :matched))
         (hot-features (and matched (plist-get scope :features)))
         (hot-changes (and matched (plist-get scope :changes)))
         (features (mapcar (lambda (name)
                             (me/spec-cockpit--feature-data
                              name (expand-file-name name features-dir) running))
                           (me/spec-cockpit--order
                            hot-features (me/spec-cockpit--feature-names store))))
         (changes (mapcar (lambda (name)
                            (cons name (me/spec-cockpit--tasks
                                        (expand-file-name name changes-dir) name)))
                          (me/spec-cockpit--order
                           hot-changes (me/spec-cockpit--change-names store))))
         (complete-p (lambda (change)
                       (let ((tasks (cdr change)))
                         (and (not (member (car change) hot-changes))
                              (> (plist-get tasks :total) 0)
                              (= (plist-get tasks :done) (plist-get tasks :total))))))
         (yours-p (lambda (change) ;. a change of the current worktree stays among the open ones
                    (and (not (member (car change) hot-changes))
                         (me/spec-cockpit--only-yours-p (cdr change)))))
         (focus me/spec-cockpit--focus)
         (linked (me/spec-org-linked))
         (known features) ;. every feature, shown or not: the scope of an item is read from them
         (change-scope (lambda (name) (me/spec-cockpit--change-scope name linked known)))
         (features (me/spec-cockpit--in-scope ;. the scope applies before any count, F and s after it
                    (lambda (feature) (me/spec-cockpit--feature-scope feature linked known))
                    features))
         (changes (me/spec-cockpit--in-scope (lambda (change) (funcall change-scope (car change)))
                                             changes))
         (yours (seq-filter yours-p (seq-remove complete-p changes)))
         (open (seq-remove (lambda (change) (or (funcall complete-p change) (funcall yours-p change)))
                           changes))
         (complete (seq-filter complete-p changes))
         (all-features (setq me/spec-cockpit--features features)) ;. a run's feature gives its round, whatever section the feature lands in
         (runs (me/spec-cockpit--in-scope
                (lambda (run) (me/spec-cockpit--run-scope run linked known))
                (me/spec-runs)))
         (agents (me/spec-cockpit--in-scope #'me/spec-cockpit--agent-scope (me/spec-agents)))
         (all (me/spec-cockpit--in-scope
               (lambda (delivery) (funcall change-scope (plist-get delivery :change)))
               (if me/panel-scope ;. a delivery lists, and takes its date from, the shown headings only
                   (me/spec-org-deliveries #'me/spec-cockpit--heading-shown-p)
                 (me/spec-org-deliveries))))
         (linked (if me/panel-scope ;. a change may be linked from headings of two scopes
                     (mapcar (lambda (entry)
                               (cons (car entry)
                                     (seq-filter (lambda (task) (me/spec-cockpit--heading-shown-p (cdr task)))
                                                 (cdr entry))))
                             linked)
                   linked))
         (deliveries (seq-filter (lambda (delivery)
                                   (or (null me/spec-cockpit--sprint-end)
                                       (and (plist-get delivery :due)
                                            (not (time-less-p me/spec-cockpit--sprint-end
                                                              (plist-get delivery :due))))))
                                 all))
         (late (seq-count (lambda (delivery)
                            (and (plist-get delivery :due)
                                 (time-less-p (plist-get delivery :due) nil)))
                          deliveries))
         (finished-p (lambda (feature) ;. its supervisor met the goal and nothing waits for you
                       (and (equal (plist-get feature :status) "stopped: goal-met")
                            (not (me/spec-cockpit--mr-pending-p ;. a push or an open merge request still waits
                                  (me/spec-cockpit--mr (plist-get feature :target))))
                            (null (plist-get feature :pending))
                            (null (plist-get (plist-get feature :goal) :open))
                            (not (member (plist-get feature :name) hot-features)))))
         (idle-p (lambda (feature) ;. no supervisor state: built by hand or left before the supervisor existed
                   (and (equal (plist-get feature :status) "no state")
                        (not (member (plist-get feature :name) hot-features)))))
         (count-questions (lambda (list)
                            (apply #'+ (mapcar (lambda (f) (length (plist-get f :pending))) list))))
         (finished (seq-filter finished-p features))
         (idle (seq-filter idle-p (seq-remove finished-p features)))
         (all-questions (funcall count-questions features))
         (features (seq-remove (lambda (f) (or (funcall finished-p f) (funcall idle-p f))) features))
         (questions (funcall count-questions features)))
    (when me/panel-scope ;. a mark on a hidden change would be archived unseen by A
      (setq me/spec-cockpit--marked
            (seq-filter (lambda (name) (assoc name changes)) me/spec-cockpit--marked)))
    (let ((count (lambda (label n face) ;. a count that asks for you stands out
                   (propertize (format "%s %d" label n) 'face (and (> n 0) face))))) ;. [fix]: not `default', which `text-scale-adjust' remaps: the count would be bigger than the rest of the header
      (me/panel-header ;. stays in place while the buffer scrolls
       (propertize "Cockpit" 'face 'bold) "   " (format-time-string "%Y-%m-%d %H:%M") "   "
       (format "execuções %d · agentes %d · " (length runs) (length agents))
       (funcall count "em espera"
                (seq-count (lambda (agent) (eq (plist-get agent :state) 'waiting)) agents)
                'warning)
       (format " · entregas %d · " (length deliveries))
       (funcall count "atrasadas" late 'error)
       (format " · perguntas %d · changes abertas %d · suas %d · completas %d"
               all-questions (length open)
               (seq-count (lambda (change) (me/spec-cockpit--only-yours-p (cdr change))) changes) ;. the current worktree's too, as the day panel counts
               (length complete))
       (and me/spec-cockpit--marked (format " · marcadas %d" (length me/spec-cockpit--marked)))
       (and focus (concat "   " (propertize "foco: o que espera por você" 'face 'warning)))
       "   " (propertize (abbreviate-file-name store) 'face 'shadow)))
    (when focus ;. the totals above count everything; the sections below keep what waits for the user
      (setq agents (seq-filter (lambda (agent) (memq (plist-get agent :state) '(waiting finished)))
                               agents)
            deliveries (seq-filter (lambda (delivery) ;. late, or due within the three days that turn it orange
                                     (and (plist-get delivery :due)
                                          (<= (- (time-to-days (plist-get delivery :due))
                                                 (time-to-days nil))
                                              3)))
                                   deliveries)
            features (seq-filter #'me/spec-cockpit--waits-p features)
            idle (seq-filter #'me/spec-cockpit--waits-p idle)
            finished nil
            open (seq-filter (lambda (change)
                               (seq-some #'me/spec-cockpit--user-task-p
                                         (plist-get (cdr change) :open)))
                             open)
            complete nil))
    (magit-insert-section (cockpit)
      (when runs
        (magit-insert-section (runs nil nil)
          (me/spec-cockpit--heading "Execuções" (length runs) "passos do supervisor e do autopilot rodando agora")
          (dolist (run runs)
            (me/spec-cockpit--insert-run run all-features)))
        (insert "\n"))
      (when agents
        (magit-insert-section (agents nil nil)
          (me/spec-cockpit--heading
           "Agentes" (length agents)
           (let ((n (apply #'+ (mapcar (lambda (agent) (length (plist-get agent :subagents))) agents))))
             (and (> n 0) (format "%d subagente%s" n (if (= n 1) "" "s")))))
          (mapc #'me/spec-cockpit--insert-agent agents))
        (insert "\n"))
      (when (or deliveries (and all me/spec-cockpit--sprint-end))
        (magit-insert-section (deliveries nil nil)
          (me/spec-cockpit--heading
           (if me/spec-cockpit--sprint-end
               (concat "Entregas até " (format-time-string "%F" me/spec-cockpit--sprint-end))
             "Entregas")
           (length deliveries)
           (and me/spec-cockpit--sprint-end "s: todas"))
          (dolist (delivery deliveries)
            (me/spec-cockpit--insert-delivery
             delivery (me/spec-cockpit--change-target (plist-get delivery :change) all-features)))
          (unless deliveries ;. an empty window keeps its heading, so s still shows how to leave it
            (insert (me/spec-cockpit--face "    nada vence nesta janela\n" 'shadow))))
        (insert "\n"))
      (when yours
        (magit-insert-section (yours nil (not focus)) ;. folded like Complete: a long list of manual checks
          (me/spec-cockpit--heading "Esperam você" (length yours) "só faltam as suas tasks")
          (pcase-dolist (`(,name . ,tasks) yours)
            (me/spec-cockpit--insert-change name tasks (not focus) (cdr (assoc name linked)))))
        (insert "\n"))
      (magit-insert-section (features nil nil)
        (me/spec-cockpit--heading "Features" (length features)
                                  (and (> questions 0) (format "%d pergunta%s" questions (if (= questions 1) "" "s"))))
        (dolist (feature features)
          (me/spec-cockpit--insert-feature
           feature (not (or focus (member (plist-get feature :name) hot-features))))))
      (insert "\n")
      (magit-insert-section (changes nil nil)
        (me/spec-cockpit--heading "Changes" (length open))
        (pcase-dolist (`(,name . ,tasks) open)
          (me/spec-cockpit--insert-change name tasks (not (or focus (member name hot-changes)))
                                          (cdr (assoc name linked)))))
      (when idle
        (insert "\n")
        (magit-insert-section (idle nil (not focus))
          (me/spec-cockpit--heading "Paradas" (length idle)
                                    (let ((n (funcall count-questions idle)))
                                      (concat "sem estado do supervisor"
                                              (if (> n 0) (format " · %d pergunta%s" n (if (= n 1) "" "s")) ""))))
          (dolist (feature idle)
            (me/spec-cockpit--insert-feature feature t))))
      (when finished
        (insert "\n")
        (magit-insert-section (finished nil t)
          (me/spec-cockpit--heading "Concluídas" (length finished) "meta atingida")
          (dolist (feature finished)
            (me/spec-cockpit--insert-feature feature t))))
      (when complete
        (insert "\n")
        (magit-insert-section (complete nil t)
          (me/spec-cockpit--heading "Completas" (length complete) "prontas para arquivar")
          (pcase-dolist (`(,name . ,tasks) complete)
            (me/spec-cockpit--insert-change name tasks t (cdr (assoc name linked))))))))
  (let ((magit-section-cache-visibility nil)) ;. [fix]: magit-section only records HIDE; the folds are drawn by a show pass from the root, which magit-mode runs after its own refresh
    (magit-section-show magit-root-section)))

(defvar me/spec-cockpit-watch-interval 2 ;> seconds between two checks of the sessions and the store while the cockpit is shown
  "Seconds between two checks of `me/spec-cockpit--watch'.")

(defvar me/spec-cockpit--watch-timer nil
  "Repeating timer of `me/spec-cockpit--watch', while a cockpit buffer lives.")

(defvar-local me/spec-cockpit--signature nil
  "What `me/spec-cockpit--signature' returned at the last redraw.")

(defun me/spec-cockpit--signature ()
  "Return what the cockpit shows that can change behind its back.
The name and state of every agent session, with the id, last tool call
and minutes running of each of its subagents; the step, last tool call and
minutes of every run (so a run redraws at most once a minute when idle,
and on each new call, seen within `me/spec-runs-interval' seconds); the
count of merge request reads that ended; and
the modification time of every tasks.md of an active change and every
goal.md, decisions.md, state file and autopilot report of a feature.
Reading it takes a few milliseconds; drawing the cockpit takes about 140."
  (let ((store (me/spec--store))
        (minutes (lambda (time) (and time (floor (float-time (time-since time)) 60)))))
    (list me/spec-cockpit--mr-tick
          (mapcar (lambda (agent)
                    (list (plist-get agent :name) (plist-get agent :state)
                          (mapcar (lambda (sub)
                                    (list (plist-get sub :id) (plist-get sub :tool)
                                          (funcall minutes (plist-get sub :start))))
                                  (plist-get agent :subagents))))
                  (me/spec-agents))
          (mapcar (lambda (run)
                    (list (plist-get run :pid) (plist-get run :subagent)
                          (plist-get run :model) (plist-get run :effort)
                          (plist-get run :tool) (funcall minutes (plist-get run :start))
                          (funcall minutes (plist-get run :time))))
                  (me/spec-runs))
          (mapcar (lambda (file) (cons file (file-attribute-modification-time
                                             (file-attributes file))))
                  (mapcan (lambda (glob) (file-expand-wildcards (expand-file-name glob store)))
                          '("changes/*/tasks.md" "features/*/goal.md"
                            "features/*/decisions.md" "features/*/state"
                            "features/*/rounds/*.autopilot.md"))))))

(defun me/spec-cockpit--watch ()
  "Redraw each shown cockpit whose sessions or store files changed.
A cockpit that is not shown in a window waits; with no cockpit buffer
left, the timer stops.  The redraw runs in the cockpit's window, so the
line kept is the one point is on there."
  (let ((buffer (get-buffer me/spec-cockpit-buffer-name)))
    (if (not buffer)
        (setq me/spec-cockpit--watch-timer (cancel-timer me/spec-cockpit--watch-timer))
      (when-let* ((window (get-buffer-window buffer t)))
        (unless (or (active-minibuffer-window) (input-pending-p))
          (with-demoted-errors "Cockpit watch: %S"
            (with-selected-window window
              (unless (equal me/spec-cockpit--signature (me/spec-cockpit--signature))
                (me/spec-cockpit-refresh)))))))))

(defun me/spec-cockpit-refresh ()
  "Read the OpenSpec store again and redraw the cockpit.
Called with g, the merge requests are read again too.
Folded sections stay folded and point stays on its entry, or on its
line number when the entry is gone.  Outside the cockpit buffer signal a
`user-error' and leave the buffer alone."
  (interactive)
  (unless (derived-mode-p 'me/spec-cockpit-mode)
    (user-error "Fora do cockpit do OpenSpec"))
  (when (called-interactively-p 'interactive) ;. g reads every merge request again, in the background
    (maphash (lambda (_target entry) (setcar entry 0)) me/spec-cockpit--mrs)
    (clrhash me/spec-agents--reads)) ;. and every session
  (setq me/spec-cockpit--signature (me/spec-cockpit--signature))
  (let ((inhibit-read-only t))
    (me/panel-keeping-point
      (erase-buffer)
      (me/spec-cockpit--insert (me/spec--store) me/spec-cockpit--scope
                               (me/spec-cockpit--running))))
  (me/panel-show-marks))

(defun me/spec-cockpit-visit ()
  "Show the rendered source of the entry at point.
A question or a task opens its own block; a feature, goal item or
deferred line opens the feature's goal.md; a change or a delivery opens
its tasks.md, taken from the openspec directory where its run works
when the store does not have it; an autopilot report line opens the
report, a decision the change's design.md; an Org task goes to its
heading; an agent switches to its buffer, and a subagent to that of its
session.
When that file does not exist (a feature with only a state file, a
change whose tasks all moved to tasks.done.md) signal a `user-error'."
  (interactive)
  (let* ((section (magit-current-section))
         (type (and section (oref section type)))
         (value (and section (oref section value)))
         (store (me/spec--store)))
    (pcase type
      ((or 'question 'task)
       (me/spec--show-item value))
      ('orgtask
       (me/spec-org-goto value))
      ('agent
       (pop-to-buffer value))
      ('subagent
       (pop-to-buffer (car value)))
      ((or 'report 'report-item 'decision)
       (let ((file (if (eq type 'report)
                       (or (plist-get (plist-get value :report) :file)
                           (expand-file-name "design.md" (me/spec-org--change-dir (plist-get value :change))))
                     value)))
         (unless (file-readable-p file)
           (user-error "Não há arquivo %s" file))
         (me/spec--show-file (file-name-nondirectory file) file)))
      ((or 'feature 'goal 'deferred 'deferred-list)
       (let* ((name (if (consp value) (car value) value))
              (file (expand-file-name (format "features/%s/goal.md" name)
                                      store)))
         (unless (file-readable-p file)
           (user-error "%s não tem goal.md" name))
         (me/spec--show-file (format "%s/goal.md" name) file)))
      ((or 'change 'delivery)
       (let ((file (expand-file-name
                    "tasks.md"
                    (or (me/spec-cockpit--change-dir value)
                        (seq-some (lambda (run)
                                    (and (equal (plist-get run :change) value)
                                         (me/spec-cockpit--change-dir value (plist-get run :cwd))))
                                  (me/spec-runs))
                        (expand-file-name value store)))))
         (unless (file-readable-p file)
           (user-error "%s não tem tasks.md" value))
         (me/spec--show-file (format "%s/tasks.md" value) file)))
      (_ (user-error "Nada para abrir aqui")))))

(defun me/spec-cockpit-sprint (&optional days)
  "Show only the Deliveries due within DAYS from today, or all of them again.
With a numeric prefix argument, DAYS is that number.  Without one, a
window of `me/spec-cockpit-sprint-days' is opened, or, when a window is
already set, it is cleared.  A delivery without a date is left out of
the window."
  (interactive "P")
  (setq me/spec-cockpit--sprint-end
        (cond (days (time-add nil (days-to-time (prefix-numeric-value days))))
              (me/spec-cockpit--sprint-end nil)
              (t (time-add nil (days-to-time me/spec-cockpit-sprint-days)))))
  (me/spec-cockpit-refresh))

(defun me/spec-cockpit-focus ()
  "Show only what waits for you, or everything again.
The focus view keeps the agents that wait or finished, the deliveries
late or due within three days, the features with a question, an
autopilot report with something unfixed or a merge request to push or
merge, and the changes with a task marked you, each with only those
rows, unfolded.  The totals of the header line still count everything."
  (interactive)
  (setq me/spec-cockpit--focus (not me/spec-cockpit--focus))
  (setq magit-section-visibility-cache nil) ;. each view starts with its own folds: the cache wins over HIDE
  (me/spec-cockpit-refresh))

(defun me/spec-cockpit-clear ()
  "Show everything again: end the focus view and the sprint window."
  (interactive)
  (when me/spec-cockpit--focus
    (setq magit-section-visibility-cache nil)) ;. as `me/spec-cockpit-focus': each view starts with its own folds
  (setq me/spec-cockpit--focus nil
        me/spec-cockpit--sprint-end nil)
  (me/spec-cockpit-refresh))

(defun me/spec-cockpit-create-task ()
  "Create the Org task of the change or delivery at point, then redraw.
See `me/spec-org-create-task'; a change that already has a task shows
it instead.  Elsewhere signal a `user-error'."
  (interactive)
  (let* ((section (magit-current-section))
         (type (and section (oref section type))))
    (unless (memq type '(change delivery))
      (user-error "O ponto não está numa change"))
    (me/spec-org-create-task (oref section value))
    (when (derived-mode-p 'me/spec-cockpit-mode)
      (me/spec-cockpit-refresh))))

(defvar me/spec-cockpit-mode-map (make-sparse-keymap)
  "Keymap of `me/spec-cockpit-mode'.
The keys are those of `me/panel-mode-map'; what only the cockpit does is
in `me/spec-cockpit-verbs' and `me/spec-cockpit-filters'.")

(defun me/spec-cockpit-apply ()
  "Type /openspec-apply-change for the change or task at point into a session.
On a task, the text names that task alone.  The session is read with
`me/spec-agents--choose'; nothing is submitted."
  (interactive)
  (let* ((section (magit-current-section))
         (task (and (eq (oref section type) 'task) (oref section value)))
         (change-section (if task (oref section parent) section))
         (change (and (memq (oref change-section type) '(change delivery))
                      (oref change-section value))))
    (unless change
      (user-error "O ponto não está numa change nem numa task dela"))
    (me/spec-agents-send
     (me/spec-agents--choose "Aplicar na sessão: ")
     (if task
         (format "/openspec-apply-change %s (só a task %s: %s)" change
                 (plist-get task :id)
                 (string-remove-prefix "[ ] " (plist-get task :title)))
       (format "/openspec-apply-change %s" change)))))

(defun me/spec-cockpit-edit ()
  "Visit the source of the question or task at point, ready to write.
A question lands after the label of its \"- Answer:\" line, so you type
the answer there; a task lands on its line (`me/spec--visit-item').
Saving the file redraws the cockpit.  Elsewhere signal a `user-error'."
  (interactive)
  (let* ((section (magit-current-section))
         (type (and section (oref section type))))
    (unless (memq type '(question task))
      (user-error "O ponto não está numa pergunta nem numa task"))
    (me/spec--visit-item (oref section value))))

(defun me/spec-cockpit--notion-text (title file line change)
  "Return the org-task request for the task TITLE at FILE:LINE of CHANGE.
CHANGE may be nil."
  (format "Use a skill org-task para enviar ao Notion, ou atualizar lá, a task \"%s\" (%s:%d)%s."
          title (abbreviate-file-name file) line
          (if change (format ", ligada à change %s" change) "")))

(defun me/spec-cockpit-notion ()
  "Type a request to send or update in Notion the Org task at point.
On an Org task line that task; on a change or delivery its linked task,
asked when there are several.  The text asks the org-task skill of the
session you pick to do it; nothing is submitted.  A change without a
linked task signals a `user-error' that points to the t key."
  (interactive)
  (let* ((section (magit-current-section))
         (orgtask-p (eq (oref section type) 'orgtask))
         (parent (if orgtask-p (oref section parent) section))
         (change (and parent (memq (oref parent type) '(change delivery)) (oref parent value)))
         (marker
          (if orgtask-p
              (oref section value)
            (let ((tasks (cdr (assoc (or change (me/spec-cockpit--change-at-point))
                                     (me/spec-org-linked)))))
              (cond ((null tasks)
                     (user-error "%s não tem task Org; t cria uma" change))
                    ((cdr tasks)
                     (cdr (assoc (completing-read "Enviar ao Notion: " tasks nil t) tasks)))
                    (t (cdar tasks))))))
         (place (org-with-point-at marker
                  (list (substring-no-properties (org-get-heading t t t t))
                        (buffer-file-name (buffer-base-buffer)) (line-number-at-pos)))))
    (me/spec-agents-send
     (me/spec-agents--choose "Notion na sessão: " (nth 1 place))
     (apply #'me/spec-cockpit--notion-text (append place (list change))))))

;;;; Writes to the store

;; A decision goes through the shared task action (`me/panel-task--act'),
;; so \\`u' takes it back.  The item is read again from the buffer about to
;; be written, which may hold edits its file has not.

(declare-function me/panel-task--fresh "me-panel-task" (buffer))
(declare-function me/panel-task--act "me-panel-task"
                  (title marker function &optional buffers forget extra))

(defun me/spec-cockpit--refuse (format &rest args)
  "Draw the panels again and signal a `user-error' of FORMAT and ARGS."
  (me/panel-redraw-all)
  (apply #'user-error format args))

(defun me/spec-cockpit--write (item parse function)
  "Call FUNCTION at the block of ITEM in the buffer of its file, then save.
PARSE is the parser of that buffer, as `me/spec--decisions-in-buffer'.
FUNCTION gets the start and the end of the block and returns the words
for what it wrote.  Return them, saying so when the buffer had unsaved
edits and was not saved.  Signal a `user-error' when ITEM is gone."
  (require 'me-panel-task)
  (let* ((file (plist-get item :source))
         (id (plist-get item :id))
         (buffer (or (find-buffer-visiting file) ;. `find-file-noselect' asks a question about a file changed on disk
                     (if (file-exists-p file)
                         (find-file-noselect file)
                       (me/spec-cockpit--refuse "%s sumiu de %s" id file)))))
    (me/panel-task--fresh buffer)
    (with-current-buffer buffer
      (let ((dirty (buffer-modified-p))
            said)
        (me/panel-task--act
         (format "%s %s" (plist-get item :owner) id)
         (copy-marker (point-min))
         (lambda ()
           (let ((now (or (seq-find (lambda (new)
                                      (and (equal (plist-get new :id) id)
                                           (eq (plist-get new :kind) (plist-get item :kind))))
                                    (save-excursion
                                      (funcall parse file (plist-get item :owner))))
                          (me/spec-cockpit--refuse "%s sumiu de %s" id file))))
             (setq said (funcall function (plist-get now :start)
                                 (copy-marker (plist-get now :end)))))))
        (concat said (if dirty " (não salvo: o arquivo tinha edições suas)" ""))))))

(defun me/spec-cockpit--accept-item (item)
  "Mark the decision of question ITEM as accepted by the user, in its file.
The \"- Answer: decided by ..., pending the user's review\" line becomes
\"- Answer: accepted by the user (YYYY-MM-DD)\"; its Decision line stays.
A round block holds several such lines: only the first is accepted.
Return a message naming the decision accepted (its D id, from the
\"- Dn:\" line above or the \"- Decision: Dn\" line below) and how many
more of the block wait.  Signal a `user-error' when the question waits
for an answer rather than a review."
  (let ((id (plist-get item :id)))
    (me/spec-cockpit--write
     item #'me/spec--decisions-in-buffer
     (lambda (start end)
       (goto-char start)
       (unless (re-search-forward me/spec-cockpit--review-re end t)
         (me/spec-cockpit--refuse "%s não tem decisão para aceitar; e responde" id))
       (replace-match (format-time-string "- Answer: accepted by the user (%F)") t t)
       (let ((decision
              (save-excursion
                (or (and (zerop (forward-line -1)) ;. round block: "- D72: ..." sits right above
                         (looking-at "^- \\(D[0-9]+\\):") (match-string-no-properties 1))
                    (and (zerop (forward-line 2)) ;. question block: "- Decision: D14 ..." right below
                         (looking-at "^- Decision: \\(D[0-9]+\\)") (match-string-no-properties 1)))))
             (left (me/spec-cockpit--count-reviews (buffer-substring-no-properties (point) end))))
         (concat (format "%s aceita" (or decision id))
                 (and decision (format " (%s)" id))
                 (if (> left 0) (format "; mais %d para revisar" left) "")))))))

(defun me/spec-cockpit--answer-item (item text)
  "Write TEXT as the user's answer to the question ITEM, in its file.
It takes the first answer line that waits: one to review, else a pending
one.  An empty TEXT writes nothing and returns nil.  Else return the
message, which names the feature to supervise again."
  (let ((answer (string-join (split-string text) " ")))
    (unless (string-empty-p answer)
      (me/spec-cockpit--write
       item #'me/spec--decisions-in-buffer
       (lambda (start end)
         (goto-char start)
         (unless (or (re-search-forward me/spec-cockpit--review-re end t)
                     (re-search-forward "^- Answer: pending.*$" end t))
           (me/spec-cockpit--refuse "%s já não espera resposta" (plist-get item :id)))
         (replace-match (format "- Answer: the user, %s: \"%s\"" (format-time-string "%F") answer)
                        t t)
         (format "rode /opsx-supervisor %s para seguir a resposta" (plist-get item :owner)))))))

(defun me/spec-cockpit--confirm-task (item)
  "Check the task ITEM of a change as confirmed by the user, with its evidence.
Only an open \"(user)\" task is checked: else signal a `user-error'.  The
evidence line closes the block, before the next task or heading, where
the verify script of opsx-autopilot looks for it."
  (let ((id (plist-get item :id)))
    (me/spec-cockpit--write
     item #'me/spec--tasks-in-buffer
     (lambda (start _end)
       (goto-char start)
       (unless (looking-at "- \\[\\( \\)\\] [0-9.]+ (user) ")
         (me/spec-cockpit--refuse "%s não é uma task sua em aberto" id))
       (replace-match "x" t t nil 1)
       (forward-line 1)
       (goto-char (if (re-search-forward "^\\(?:#\\|- \\[\\)" nil t)
                      (match-beginning 0)
                    (point-max)))
       (skip-chars-backward " \t\n")
       (end-of-line)
       (insert (format-time-string "\n  - Evidence: confirmed by the user (%F)"))
       (format "task %s confirmada" id)))))

(defun me/spec-cockpit-accept ()
  "Accept the decision the supervisor or Claude took on the question at point.
Only a question marked review has one; see `me/spec-cockpit--accept-item'.
Then redraw and move to the next line."
  (interactive)
  (let ((section (magit-current-section)))
    (unless (and section (eq (oref section type) 'question))
      (user-error "O ponto não está numa pergunta"))
    (let ((msg (me/spec-cockpit--accept-item (oref section value))))
      (me/spec-cockpit-refresh)
      (message "%s" msg))))

(defun me/spec-cockpit-propose-deferred ()
  "Type a request to draft the propose text of the deferred item at point.
It goes to /opsx-supervisor, whose interactive session drafts the text,
asks for your approval and queues it; nothing is submitted."
  (interactive)
  (let ((section (magit-current-section)))
    (unless (and section (eq (oref section type) 'deferred))
      (user-error "O ponto não está num item adiado"))
    (pcase-let ((`(,feature ,id ,title) (oref section value)))
      (me/spec-agents-send
       (me/spec-agents--choose "Propor na sessão: ")
       (format "/opsx-supervisor %s: redija o texto de /openspec-propose para o %s (%s)"
               feature id title)))))

(defun me/spec-cockpit-mark ()
  "Mark or unmark the change at point for `me/spec-cockpit-archive', then move on."
  (interactive)
  (let ((change (me/spec-cockpit--change-at-point)))
    (setq me/spec-cockpit--marked
          (if (member change me/spec-cockpit--marked)
              (delete change me/spec-cockpit--marked)
            (append me/spec-cockpit--marked (list change))))
    (me/spec-cockpit-refresh)
    (ignore-error user-error (magit-section-forward)))) ;. the last section has no next one

(defun me/spec-cockpit-unmark-all ()
  "Unmark every change."
  (interactive)
  (setq me/spec-cockpit--marked nil)
  (me/spec-cockpit-refresh))

(defun me/spec-cockpit--archive-text (changes)
  "Return the archive request typed for CHANGES, a non-empty list."
  (concat (format "/openspec-archive-change %s" (car changes))
          (if (cdr changes)
              (format " (depois, um de cada vez, também: %s)" (string-join (cdr changes) ", "))
            "")))

(defun me/spec-cockpit-archive ()
  "Type /openspec-archive-change for the marked changes, or the one at point.
On a task the change is its own.  The session is read with
`me/spec-agents--choose'; nothing is submitted.  The marks go once typed."
  (interactive)
  (let ((changes (or me/spec-cockpit--marked (list (me/spec-cockpit--change-at-point)))))
    (me/spec-agents-send (me/spec-agents--choose "Arquivar na sessão: ")
                         (me/spec-cockpit--archive-text changes))
    (when me/spec-cockpit--marked
      (setq me/spec-cockpit--marked nil)
      (me/spec-cockpit-refresh))))

;;;; Merge requests

(defun me/spec-cockpit--change-target (change features)
  "Return the (DIR . BRANCH) of CHANGE's merge request, or nil.
The feature among FEATURES whose goal.md lists CHANGE gives its worktree
and branch; else the worktree `x w' made for CHANGE, whose branch has the
change's name."
  (or (plist-get (seq-find (lambda (feature) (member change (plist-get feature :changes))) features)
                 :target)
      (when-let* ((dir (me/spec-cockpit--worktree-dir change)))
        (cons (directory-file-name (expand-file-name dir)) change))))

(defun me/spec-cockpit--target-at-point ()
  "Return the (DIR . BRANCH) of the entry at point, for its merge request.
A merge request row, a feature or a change, or a line inside one."
  (let ((section (magit-current-section)))
    (while (and section (not (memq (oref section type) '(mr feature change delivery))))
      (setq section (oref section parent)))
    (or (pcase (and section (oref section type))
          ('mr (oref section value))
          ('feature (plist-get (seq-find (lambda (feature)
                                           (equal (plist-get feature :name) (oref section value)))
                                         me/spec-cockpit--features)
                               :target))
          ((or 'change 'delivery)
           (me/spec-cockpit--change-target (oref section value) me/spec-cockpit--features)))
        (user-error "Sem branch aqui: o goal.md de uma feature nomeia um, x w cria um para uma change"))))

(defun me/spec-cockpit-open-mr ()
  "Open in the browser the merge request of the entry at point."
  (interactive)
  (let* ((target (me/spec-cockpit--target-at-point))
         (url (plist-get (plist-get (me/spec-cockpit--mr target) :mr) :url)))
    (if url
        (browse-url url)
      (user-error "Nenhum merge request conhecido para %s (g lê de novo)" (cdr target)))))

(defun me/spec-cockpit--push-text (target data)
  "Return the push request for TARGET, a (DIR . BRANCH), with merge request DATA."
  (let ((mr (plist-get data :mr)))
    (if (equal (plist-get mr :state) "opened")
        (format "Faz o push dos commits novos do branch %s (worktree %s); o MR !%s já está aberto."
                (cdr target) (abbreviate-file-name (car target)) (plist-get mr :iid))
      (format "Faz o push do branch %s (worktree %s) e abre o MR no GitLab, com a descrição da task ligada (skill org-task)."
              (cdr target) (abbreviate-file-name (car target))))))

(defun me/spec-cockpit-push ()
  "Type a request to push the branch at point and open its merge request.
When the merge request is already open the request only pushes.  The
session is read with `me/spec-agents--choose', those in the worktree
first; nothing is submitted."
  (interactive)
  (let ((target (me/spec-cockpit--target-at-point)))
    (me/spec-agents-send (me/spec-agents--choose "Push na sessão: " (file-name-as-directory (car target)))
                         (me/spec-cockpit--push-text target (me/spec-cockpit--mr target)))))

(defun me/spec-cockpit--close-text (change places)
  "Return the close request of CHANGE whose Org tasks at PLACES went DONE.
PLACES are (TITLE FILE LINE); the request archives CHANGE, then asks the
org-task skill to update those tasks in Notion."
  (concat (me/spec-cockpit--archive-text (list change))
          (if places
              (format " (depois, use a skill org-task para atualizar no Notion %s, já marcada%s DONE no org)"
                      (mapconcat (lambda (place)
                                   (format "a task \"%s\" (%s:%d)" (nth 0 place)
                                           (abbreviate-file-name (nth 1 place)) (nth 2 place)))
                                 places " e ")
                      (if (cdr places) "s" ""))
            "")))

(defun me/spec-cockpit-close (change)
  "Close the delivery of CHANGE: its Org tasks DONE, then archive and Notion.
Ask first, and say so when the merge request is not known to be merged.
Then mark the open Org tasks linked to CHANGE DONE and save their files,
and type into a session you pick /openspec-archive-change with the
request to update those tasks in Notion with the org-task skill; nothing
is submitted."
  (interactive (list (me/spec-cockpit--change-at-point)))
  (let* ((markers (seq-filter #'me/spec-org--open-p
                              (mapcar #'cdr (cdr (assoc change (me/spec-org-linked))))))
         (target (me/spec-cockpit--change-target change me/spec-cockpit--features))
         (data (and target (me/spec-cockpit--mr target)))
         (mr (plist-get data :mr))
         (note (cond ((or (null target) (equal (plist-get mr :state) "merged")) "")
                     (mr (format "MR !%s está %s, sem merge.  " (plist-get mr :iid) (plist-get mr :state)))
                     (data "Sem MR para este branch.  ")
                     (t "MR ainda não lido.  "))))
    (unless (y-or-n-p (format "%sFechar %s: %d task%s Org como DONE e arquivar%s? "
                              note change (length markers) (if (= (length markers) 1) "" "s")
                              (if markers " e atualizar o Notion" "")))
      (user-error "Nada foi fechado"))
    (let ((places (mapcar (lambda (marker)
                            (org-with-point-at marker
                              (let ((place (list (substring-no-properties (org-get-heading t t t t))
                                                 (buffer-file-name (buffer-base-buffer))
                                                 (line-number-at-pos))))
                                (org-todo "DONE")
                                (save-buffer)
                                place)))
                          markers)))
      (me/spec-cockpit-refresh) ;. before the send, which shows the session's buffer
      (me/spec-agents-send (me/spec-agents--choose "Fechar na sessão: ")
                           (me/spec-cockpit--close-text change places)))))

;;;; Supervisor

(defun me/spec-cockpit--feature-at-point ()
  "Return the name of the feature at point: its section or one of its lines."
  (let ((section (magit-current-section)))
    (while (and section (not (eq (oref section type) 'feature)))
      (setq section (oref section parent)))
    (if section (oref section value) (user-error "O ponto não está numa feature"))))

(defun me/spec-cockpit-supervise (feature)
  "Type /opsx-supervisor FEATURE into a session you pick, not submitted.
The supervisor's interactive step expects the feature's worktree, so pick
a session opened there."
  (interactive (list (me/spec-cockpit--feature-at-point)))
  (me/spec-agents-send (me/spec-agents--choose "Supervisionar na sessão: ")
                       (format "/opsx-supervisor %s" feature)))

(defun me/spec-cockpit-stop-supervisor (feature)
  "Stop the supervisor unit of FEATURE after asking, then redraw."
  (interactive (list (me/spec-cockpit--feature-at-point)))
  (unless (member feature (me/spec-cockpit--running))
    (user-error "O supervisor de %s não está rodando" feature))
  (when (yes-or-no-p (format "Parar o supervisor de %s? " feature))
    (with-temp-buffer
      (unless (zerop (call-process "systemctl" nil t nil "--user" "stop"
                                   (concat "opsx-supervise-" feature)))
        (user-error "O systemctl falhou: %s" (string-trim (buffer-string)))))
    (when (derived-mode-p 'me/spec-cockpit-mode)
      (me/spec-cockpit-refresh))))

(defun me/spec-cockpit-handback (feature)
  "Show the handback.md of FEATURE, what its last stop left for you."
  (interactive (list (me/spec-cockpit--feature-at-point)))
  (let ((file (expand-file-name (format "features/%s/handback.md" feature) (me/spec--store))))
    (unless (file-readable-p file)
      (user-error "%s não tem handback.md" feature))
    (me/spec--show-file (format "%s/handback.md" feature) file)))

;;;; Resume

(defun me/spec-cockpit-last-reply ()
  "Show the last answer of the agent session at point, rendered as Org.
See `me/spec-agents-last-reply'."
  (interactive)
  (let ((section (magit-current-section)))
    (unless (and section (eq (oref section type) 'agent))
      (user-error "O ponto não está numa sessão de agente"))
    (me/spec-agents-last-reply
     (or (seq-find (lambda (agent) (eq (plist-get agent :buffer) (oref section value)))
                   (me/spec-agents))
         (user-error "A sessão não existe mais")))))

(defun me/spec-cockpit-resume ()
  "Resume a past Claude session of the directory at point, in claude-code-ide.
The directory is the agent's on an agent row, the worktree of the change
at point when `x w' made one, else one you pick.  See `me/spec-agents-resume'."
  (interactive)
  (let* ((section (magit-current-section))
         (type (and section (oref section type))))
    (me/spec-agents-resume
     (or (and (eq type 'agent)
              (buffer-local-value 'default-directory (oref section value)))
         (when-let* ((change (ignore-errors (me/spec-cockpit--change-at-point))))
           (me/spec-cockpit--worktree-dir change))
         (project-prompt-project-dir)))))

(declare-function magit-diff-range "magit-diff" (rev-or-range &optional args files))

(defun me/spec-cockpit--worktree-dir (change)
  "Return the known project directory named CHANGE, the worktree `x w' made."
  (seq-find (lambda (root) (equal (file-name-nondirectory (directory-file-name root)) change))
            (project-known-project-roots)))

(defun me/spec-cockpit--diff-base (dir)
  "Return the commit where the worktree DIR branched from its main worktree.
That is the merge base of DIR's HEAD and the HEAD of the first worktree
`git worktree list' names, the repository the worktree was made from."
  (let ((default-directory dir))
    (with-temp-buffer
      (call-process "git" nil t nil "worktree" "list" "--porcelain")
      (goto-char (point-min))
      (unless (re-search-forward "^HEAD \\([0-9a-f]+\\)" nil t)
        (user-error "Não há worktree git em %s" dir))
      (let ((main (match-string 1)))
        (erase-buffer)
        (unless (zerop (call-process "git" nil t nil "merge-base" "HEAD" main))
          (user-error "Sem merge base em %s" dir))
        (string-trim (buffer-string))))))

(defun me/spec-cockpit-diff (change)
  "Show the diff of CHANGE's worktree since it branched, uncommitted work included.
The worktree is the known project named CHANGE (`x w' makes and remembers
it).  In the diff, `C-c m' on a hunk comments to a session."
  (interactive (list (me/spec-cockpit--change-at-point)))
  (let ((dir (or (me/spec-cockpit--worktree-dir change)
                 (user-error "%s não tem worktree; x w cria um" change))))
    (let ((default-directory dir))
      (magit-diff-range (me/spec-cockpit--diff-base dir)))))

(declare-function project-prompt-project-dir "project" (&optional prompt))
(declare-function project-remember-project "project" (pr &optional no-write))
(declare-function tabspaces-switch-or-create-workspace "tabspaces" (&optional workspace))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function claude-code-ide "claude-code-ide" ())

(defun me/spec-cockpit--change-at-point ()
  "Return the name of the change at point: its section, a task or delivery of it."
  (let* ((section (magit-current-section))
         (section (if (eq (oref section type) 'task) (oref section parent) section)))
    (or (and (memq (oref section type) '(change delivery)) (oref section value))
        (user-error "O ponto não está numa change nem numa task dela"))))

(defun me/spec-cockpit--open-worktree (dir)
  "Open DIR in a tab named after it, with Magit and a Claude session.
The tab comes from `tabspaces-switch-or-create-workspace', which asks
nothing; `tabspaces-open-or-create-project-and-workspace' would run the
project switch commands, and the first of them prompts for a file."
  (when-let* ((project (project-current nil dir)))
    (project-remember-project project))
  (tabspaces-switch-or-create-workspace
   (file-name-nondirectory (directory-file-name dir)))
  (let ((default-directory dir))
    (magit-status-setup-buffer dir)
    (claude-code-ide)))

(defun me/spec-cockpit-worktree (change repo)
  "Work on CHANGE in its own git worktree of REPO, with a tab and a Claude session.
The worktree is REPO's sibling directory named CHANGE, on branch CHANGE,
made from REPO's current commit (or from the branch when it exists).  An
existing worktree there is reused."
  (interactive (list (me/spec-cockpit--change-at-point)
                     (project-prompt-project-dir)))
  (let* ((repo (file-name-as-directory (expand-file-name repo)))
         (dir (file-name-as-directory
               (expand-file-name change (file-name-directory (directory-file-name repo))))))
    (unless (file-directory-p dir)
      (let* ((default-directory repo)
             (branch-p (zerop (call-process "git" nil nil nil "show-ref" "--verify" "--quiet"
                                            (concat "refs/heads/" change))))
             (args (if branch-p
                       (list "worktree" "add" dir change)
                     (list "worktree" "add" "-b" change dir))))
        (with-temp-buffer
          (unless (zerop (apply #'call-process "git" nil t nil args))
            (user-error "O git worktree add falhou: %s" (string-trim (buffer-string)))))))
    (me/spec-cockpit--open-worktree dir)))

(defun me/spec-cockpit--on-p (&rest types)
  "Return non-nil when the section at point has one of TYPES."
  (when-let* ((section (magit-current-section)))
    (memq (oref section type) types)))

(defun me/spec-cockpit--change-p ()
  "Return non-nil when point is on a change, a delivery or a task of one."
  (ignore-errors (me/spec-cockpit--change-at-point)))

(defun me/spec-cockpit--feature-p ()
  "Return non-nil when point is on a feature or one of its lines."
  (ignore-errors (me/spec-cockpit--feature-at-point)))

(defun me/spec-cockpit--target-p ()
  "Return non-nil when the entry at point has a branch for a merge request."
  (ignore-errors (me/spec-cockpit--target-at-point)))

(transient-define-prefix me/spec-cockpit-filters ()
  "Filtros do cockpit."
  [["Filtros"
    ("F" "foco: só o que espera por você" me/spec-cockpit-focus)
    ("s" "janela de sprint das Deliveries" me/spec-cockpit-sprint)]])

(transient-define-prefix me/spec-cockpit-verbs ()
  "Comandos que só o cockpit tem; os que não valem aqui ficam apagados."
  [["Change"
    ("a" "aplicar" me/spec-cockpit-apply :inapt-if-not me/spec-cockpit--change-p)
    ("d" "diff da worktree" me/spec-cockpit-diff :inapt-if-not me/spec-cockpit--change-p)
    ("w" "worktree, aba e sessão" me/spec-cockpit-worktree :inapt-if-not me/spec-cockpit--change-p)
    ("t" "task no Org" me/spec-cockpit-create-task
     :inapt-if-not (lambda () (me/spec-cockpit--on-p 'change 'delivery)))
    ("A" "arquivar (as marcadas)" me/spec-cockpit-archive
     :inapt-if-not (lambda () (or me/spec-cockpit--marked (me/spec-cockpit--change-p))))
    ("C" "fechar depois do merge" me/spec-cockpit-close :inapt-if-not me/spec-cockpit--change-p)]
   ["Feature"
    ("r" "supervisionar" me/spec-cockpit-supervise :inapt-if-not me/spec-cockpit--feature-p)
    ("k" "parar o supervisor" me/spec-cockpit-stop-supervisor :inapt-if-not me/spec-cockpit--feature-p)
    ("h" "handback.md" me/spec-cockpit-handback :inapt-if-not me/spec-cockpit--feature-p)
    ("f" "propor um item adiado" me/spec-cockpit-propose-deferred
     :inapt-if-not (lambda () (me/spec-cockpit--on-p 'deferred)))
    ""
    "Merge request"
    ("o" "abrir no navegador" me/spec-cockpit-open-mr :inapt-if-not me/spec-cockpit--target-p)
    ("P" "push" me/spec-cockpit-push :inapt-if-not me/spec-cockpit--target-p)]
   ["Task"
    ("N" "enviar ao Notion" me/spec-cockpit-notion
     :inapt-if-not (lambda () (or (me/spec-cockpit--on-p 'orgtask) (me/spec-cockpit--change-p))))
    ""
    "Sessão"
    ("R" "retomar uma sessão antiga" me/spec-cockpit-resume)
    ("l" "última resposta, renderizada" me/spec-cockpit-last-reply
     :inapt-if-not (lambda () (me/spec-cockpit--on-p 'agent)))]])

(define-derived-mode me/spec-cockpit-mode magit-section-mode "Cockpit"
  "Major mode of the OpenSpec cockpit buffer.
The keys are those of every panel (`me/panel-mode'); \\`y' accepts the
decision the supervisor took on a question marked review, \\`e' visits a
question or a task to answer it, and \\`m' marks an Org task for the task
keys, or else the change at point for the archive.
\\`/' filters: the focus view (`me/spec-cockpit-focus') and the sprint
window of Deliveries (`me/spec-cockpit-sprint').  \\`x' opens what only
the cockpit does on the change, feature or session at point, listed in
`me/spec-cockpit-verbs'.  The totals stay in the header line.
A running feature shows its phase and, in the run phase, the change the
autopilot works on with its task bar; each change of the last round has
an autopilot line with its open questions, findings outside the diff and
decisions taken without you.
The buffer never writes to the store; \\`x t' writes only the Org task file.
It is drawn again when its window gets wider or narrower or its font
another size, so the rows keep fitting (`me/panel-mode'), and when a
session changes state or a store file changes (`me/spec-cockpit--watch')."
  (setq-local me/panel-marks-function #'me/panel-show-marks
              me/panel-mark-rows-function #'me/spec-cockpit--row-task
              me/panel-visit-function #'me/spec-cockpit-visit
              me/panel-task-function #'me/spec-cockpit--tasks-at-point
              me/panel-filter-menu 'me/spec-cockpit-filters
              me/panel-clear-function #'me/spec-cockpit-clear
              me/panel-verb-menu 'me/spec-cockpit-verbs
              me/panel-decide-functions
              (list :accept #'me/spec-cockpit-accept :answer #'me/spec-cockpit-edit
                    :mark #'me/spec-cockpit-mark :unmark #'me/spec-cockpit-unmark-all))
  (setq-local me/panel-redraw-function #'me/spec-cockpit-refresh) ;. the rows are cut and the bars scaled for one width and one font
  (me/panel-mode 1)
  (unless (timerp me/spec-cockpit--watch-timer)
    (setq me/spec-cockpit--watch-timer
          (run-at-time me/spec-cockpit-watch-interval me/spec-cockpit-watch-interval
                       #'me/spec-cockpit--watch))))

;;;###autoload
(defun me/spec-cockpit-prewarm (&optional step)
  "Load and read what the first cockpit needs, so `C-c O' opens fast.
That is this package (loaded by calling this), the Org agenda files
\(STEP 1) and the parse cache of the store (STEP 2): about 0.9 s once
after a restart, 0.1 s after it.  Each step runs in its own idle moment,
the next one half a second of idleness later, so a key pressed meanwhile
waits for one step at most.  Meant for an idle timer; an error, a
missing store for instance, is only logged."
  (let ((step (or step 0)))
    (with-demoted-errors "Cockpit prewarm: %S"
      (pcase step
        (1 (me/spec-org-linked))
        (2 (with-temp-buffer
             (magit-section-mode) ;. not the cockpit mode: no watch timer, no resize hook
             (let ((inhibit-read-only t))
               (me/spec-cockpit--insert (me/spec--store) nil nil))))))
    (when (< step 2)
      (run-with-idle-timer (time-add (or (current-idle-time) 0) 0.5) nil ;. relative to this idle period, else it waits for the next one
                           #'me/spec-cockpit-prewarm (1+ step)))))

;;;###autoload
(defun me/spec-cockpit ()
  "Show the OpenSpec cockpit: features with their supervisor runs, and changes.
The features and changes of the current worktree and branch come first
and expanded.  Opening again forgets the folds the user made, so the new
scope's entries start expanded; `g' keeps them.  See `me/spec-cockpit-mode'
for the keys."
  (interactive)
  (me/spec--store)
  (let* ((context (me/spec--context))
         (scope (me/spec--scope (car context) (cdr context)))
         (buffer (get-buffer-create me/spec-cockpit-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'me/spec-cockpit-mode)
        (me/spec-cockpit-mode))
      (setq me/spec-cockpit--scope scope)
      ;; The cache of folded sections wins over the HIDE argument of
      ;; `magit-insert-section', so an old fold would outlive the new scope.
      (setq magit-section-visibility-cache nil))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (me/spec-cockpit-refresh))))

(provide 'me-spec-cockpit)
;;; me-spec-cockpit.el ends here
