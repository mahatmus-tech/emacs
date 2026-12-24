;;; me-panel-look.el --- The colours, icons and faces of the panels -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: faces, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; One place for what a colour, an icon and a text level mean in every
;; panel.  It requires nothing: me-panel needs it, and so does the drawing
;; of the day panel, which loads without Org or magit-section.
;;
;; The four colours were checked over all pairs, on #1c1c1e and on white,
;; to be told apart also without red-green vision.  On white amber and
;; green have less than 3:1 of contrast, so text never takes them and
;; every state is also said in words.  Focus is not a fifth colour: it is
;; the text colour of the theme.

;;; Code:

(defconst me/panel-colors ;> one meaning per colour, fixed so they read the same outside Emacs
  '((plan . "#3f8fe0") ;. events, runs, progress on pace, NEXT
    (wait . "#c08f0a") ;. waits for the user, at risk, WAIT, INBOX
    (late . "#e23d5b") ;. late
    (done . "#2bb39b")) ;. done, closed, heatmap
  "Alist from the meaning of a colour of the panels to its \"#rrggbb\".")

(defconst me/panel-type-icons ;> the same Nerd Font character for a type in every panel
  '((task . ?\U000f0130) ;. nf-md-checkbox_blank_circle_outline
    (milestone . ?\U000f023b) ;. nf-md-flag
    (agent . ?\U000f06a9) ;. nf-md-robot
    (run . ?\U000f040d) ;. nf-md-play_circle_outline
    (question . ?\U000f0625) ;. nf-md-help_circle_outline
    (change . ?\U000f062c) ;. nf-md-source_branch
    (merge-request . ?\U000f062d) ;. nf-md-source_merge
    (event . ?\U000f00ed) ;. nf-md-calendar
    (inbox . ?\U000f0687) ;. nf-md-inbox
    (project . ?\U000f0256)) ;. nf-md-folder_outline
  "Alist from a type of item to the character of its icon.
`me/panel-icon' draws one, where the display can.")

(defface me/panel-section '((t :inherit bold :height 1.15)) ;> the heading of a section
  "Face of the heading of a section of a panel."
  :group 'faces)

(defface me/panel-name '((t :inherit bold)) ;> a project, a feature or an item
  "Face of the name of a project, a feature or an item of a panel."
  :group 'faces)

(provide 'me-panel-look)
;;; me-panel-look.el ends here
