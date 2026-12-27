;;; 8color-brown-theme.el --- -*- lexical-binding: t; -*-

;; ============================================================================
;;; Vanilla faces
;; ============================================================================
;; Dark, warm, systematic, simple and aesthetically pleasing.  No #73f.
;; Unspecified faces are handled by the dark part of the vanilla theme.
;; ----------------------------------------------------------------------------
(deftheme 8color-brown
  "8 #??? colors: combining f(15), b, 7 and 3 plus some dusty brownish colors.\n
| #210 | background      | #dcb | default text    |
| #f7b | error/todo      | #432 | shadow/region   |
| #fb3 | warning/heading | #3bf | comment/tag     |
| #7f3 | success/done    | #3f7 | builtin/link    |\n
I use 4 color magnitutes to make green colors darker."
  :background-mode 'dark
  :kind 'color-scheme
  :family '8color)

(let ((class '((class color) (min-colors 89))))
  (custom-theme-set-faces
   '8color-brown
   ;; ----------------------------------------------------------------------------
   ;; Special faces.
   `(default
     ((,class (:foreground "#dcb" :background "#210"))))
   `(error
     ((,class (:background "#f7b"))))
   `(warning
     ((,class (:foreground "#fb3"))))
   `(success
     ((,class (:foreground "#7f3"))))
   ;; ----------------------------------------------------------------------------
   ;; font-lock.
   `(font-lock-comment-face
     ((,class (:foreground "#3bf" :slant italic))))
   `(font-lock-string-face
     ((,class (:foreground "#3bf"))))
   `(font-lock-builtin-face
     ((,class (:foreground "#3f7"))))
   `(font-lock-type-face
     ((,class (:foreground "#3f7"))))
   `(font-lock-constant-face
     ((,class (:foreground "#3f7"))))
   `(font-lock-variable-name-face
     ((,class (:foreground "#3f7"))))
   `(font-lock-function-name-face
     ((,class (:foreground "#7f3"))))
   `(font-lock-keyword-face
     ((,class (:foreground "#fb3"))))
   `(font-lock-number-face
     ((,class (:foreground "#f7b"))))
   `(font-lock-warning-face
     ((,class (:underline nil))))
   ;; ----------------------------------------------------------------------------
   ;; Decorations.
   `(vertical-border
     ((,class (:foreground "#432"))))
   `(scroll-bar
     ((,class (:foreground "#432"))))
   `(shadow
     ((,class (:foreground "#432"))))
   `(match
     ((,class (:background "#432"))))
   `(region
     ((,class (:background "#432"))))
   `(highlight
     ((,class (:background "#432"))))
   `(lazy-highlight
     ((,class (:background "#432"))))
   `(isearch
     ((,class (:foreground "#210" :background "#dcb"))))
   `(isearch-fail
     ((,class (:foreground "#210" :background "#fb3"))))
   `(fringe
     ((,class (:foreground "#432" :background "#210"))))
   `(bookmark-face
     ((,class (:foreground "#432"))))
   `(line-number
     ((,class (:foreground "#432" :background "#210" :height .8))))
   `(line-number-current-line
     ((,class (:foreground "#210" :background "#432" :weight bold :height .8))))
   `(mode-line
     ((,class (:foreground "#210" :background "#432" :box nil :height .8))))
   `(mode-line-inactive
     ((,class (:foreground "#432" :background "#210" :box nil :overline t :height .8))))
   `(mode-line-highlight
     ((,class (:box (:line-width 1 :color "#3bf" :style released-button)))))
   `(tab-bar
     ((,class (:foreground "#432" :background "#210" :weight bold :box nil :height .8))))
   `(tab-bar-tab
     ((,class (:foreground "#210" :background "#432" :box t))))
   `(tab-bar-tab-inactive
     ((,class (:foreground "#432" :background "#210" :box nil))))
   (unless (version<= emacs-version "31.0")
     `(tab-bar-tab-highlight
       ((,class (:box (:line-width 1 :color "#3bf" :style released-button))))))

   ;; ============================================================================
;;; Org
   ;; ============================================================================
   `(org-document-title
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-1
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-2
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-3
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-4
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-5
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-6
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-7
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-level-8
     ((,class (:foreground "#fb3" :weight bold :height 1.25))))
   `(org-todo
     ((,class (:foreground "#f7b" :height .8))))
   `(org-done
     ((,class (:foreground "#7f3" :height .8))))
   `(org-headline-done
     ((,class (:foreground "#3bf"))))
   `(org-ellipsis
     ((,class (:foreground "#3bf" :weight normal :underline nil :height .8))))
   `(org-document-info-keyword
     ((,class (:foreground "#3bf" :weight normal :height .8))))
   `(org-special-keyword
     ((,class (:foreground "#3bf" :weight normal :height .8))))
   `(org-checkbox
     ((,class (:foreground "#3bf" :background "#210" :box nil :height .8))))
   `(org-tag
     ((,class (:foreground "#3bf" :weight normal))))
   `(org-table
     ((,class (:foreground "#3bf" :height .8))))
   `(org-formula
     ((,class (:foreground "#3bf" :height .8))))
   `(org-code
     ((,class (:foreground "#3f7"))))
   `(org-verbatim
     ((,class (:foreground "#3f7" :box (:line-width 1 :color "#3bf" :style released-button)))))
   `(org-drawer
     ((,class (:foreground "#3f7" :height .8))))
   `(org-priority
     ((,class (:foreground "#3f7" :height .8))))
   `(org-footnote
     ((,class (:foreground "#3f7" :underline nil :height .8))))
   `(org-date
     ((,class (:foreground "#3f7" :underline nil :height .8))))
   `(org-link
     ((,class (:foreground "#3f7"))))
   `(org-block-begin-line
     ((,class (:foreground "#3f7" :height .8))))
   `(org-block-end-line
     ((,class (:foreground "#3f7"))))
   `(org-block
     ((,class (:foreground "#dcb"))))
   ;; ----------------------------------------------------------------------------
   ;; Bullets.
   `(org-superstar-leading
     ((,class (:foreground "#432" :height .8))))
   `(org-superstar-header-bullet
     ((,class (:foreground "#3bf" :slant normal :height .8))))
   `(org-superstar-item
     ((,class (:foreground "#fb3" :height .8))))

   ;; ============================================================================
;;; Agenda
   ;; ============================================================================
   `(header-line
     ((,class (:foreground "#fb3" :background "#210" :weight bold :height 1.25))))
   `(org-agenda-structure
     ((,class (:foreground "#fb3" :background "#210" :box nil :weight bold :height 1.25))))
   `(org-column
     ((,class (:background "#210"))))
   `(org-warning
     ((,class (:foreground "#f7b"))))
   `(org-agenda-done
     ((,class (:foreground "#3bf" :slant normal))))
   `(org-time-grid
     ((,class (:foreground "#3bf"))))
   `(calendar-weekday-header
     ((,class (:foreground "#3bf"))))
   `(org-agenda-calendar-event
     ((,class (:foreground "#dcb"))))
   `(org-agenda-clocking
     ((,class (:foreground "#3bf" :background "#432"))))
   `(org-agenda-date
     ((,class (:foreground "#3bf" :background "#210" :box nil :weight normal))))
   `(org-agenda-date-weekend
     ((,class (:foreground "#3bf" :background "#210" :box nil :weight normal :underline nil))))
   `(org-agenda-date-today
     ((,class (:foreground "#3f7" :background "#210" :box nil :weight normal :underline nil :slant normal :inverse-video nil))))
   `(org-upcoming-distant-deadline
     ((,class (:foreground "#7f3"))))
   `(org-upcoming-deadline
     ((,class (:foreground "#7f3"))))
   `(org-imminent-deadline
     ((,class (:foreground "#fb3" :weight normal))))
   `(org-scheduled
     ((,class (:foreground "#dcb"))))
   `(org-scheduled-today
     ((,class (:foreground "#7f3"))))
   `(org-scheduled-previously
     ((,class (:foreground "#fb3"))))
   ;; ----------------------------------------------------------------------------
   ;; Habit.
   `(org-habit-clear-face
     ((,class (:foreground "#3bf" :background "#432" :weight bold))))
   `(org-habit-clear-future-face
     ((,class (:background "#432"))))
   `(org-habit-overdue-face
     ((,class (:foreground "#3bf" :background "#f7b" :weight bold))))
   `(org-habit-overdue-future-face
     ((,class (:background "#3f7"))))
   `(org-habit-alert-face
     ((,class (:foreground "#3bf" :background "#fb3" :weight bold))))
   `(org-habit-alert-future-face
     ((,class (:background "#fb3"))))
   `(org-habit-ready-face
     ((,class (:foreground "#3bf" :background "#7f3" :weight bold))))
   `(org-habit-ready-future-face
     ((,class (:background "#7f3"))))

   ;; ============================================================================
;;; Misc. other packages
   ;; ============================================================================
   `(help-key-binding
     ((,class (:foreground "#dcb" :background "#432" :weight bold))))
   `(keycast-key
     ((,class (:foreground "#210" :background "#432" :box t :height .8))))
   `(dired-ignored
     ((,class (:foreground "#3bf"))))
   `(aw-leading-char-face
     ((,class (:foreground "#fb3" :height 1.0))))
   `(ivy-current-match ; `counsel' use this face.
     ((,class (:foreground "#7f3" :background "#432"))))
   `(indent-guide-face
     ((,class (:inherit 'shadow))))
   `(dired-ignored
     ((,class (:foreground "#3bf"))))
   `(marginalia-documentation
     ((,class (:foreground "#3bf"))))
   `(corfu-default
     ((,class (:foreground "#432" :background "#210"))))
   `(corfu-current
     ((,class (:foreground "#210" :background "#432"))))
   `(flyspell-duplicate
     ((,class (:underline (:style wave :color "#fb3")))))
   `(flyspell-incorrect
     ((,class (:underline (:style wave :color "#f7b")))))
   `(show-paren-match
     ((,class (:foreground "#dcb" :background "#432" :weight bold))))
   `(rainbow-delimiters-base-error-face
     ((,class (:foreground "#dcb" :background "#f7b" :weight bold))))
   `(rainbow-delimiters-depth-1-face
     ((,class (:foreground "#7f3"))))
   `(rainbow-delimiters-depth-2-face
     ((,class (:foreground "#fb3"))))
   `(rainbow-delimiters-depth-3-face
     ((,class (:foreground "#3f7"))))
   `(tab-line
     ((,class (:foreground "#432" :background "#210" :overline t :box nil))))
   `(tab-line-tab ;; active tab in another frame
     ((,class (:box nil :inherit 'tab-line))))
   `(tab-line-tab-current
     ((,class (:foreground "#210" :background "#432" :box nil))))
   `(tab-line-tab-modified
     ((,class (:foreground "#210" :background "#432" :box nil))))
   `(tab-line-tab-inactive
     ((,class (:foreground "#432" :background "#210" :box nil))))
   `(tab-line-highlight ;; mouseover
     ((,class (:foreground "#432" :background "#210" :box (:line-width 1 :color "#3bf" :style released-button)))))))

(custom-theme-set-variables
 '8color-brown
 '(ansi-color-names-vector ["#000" "#f00" "#0f0" "#ff0" "#00f" "#f0f" "#0ff" "#fff"]))

(provide-theme '8color-brown)

;;; 8color-brown-theme.el ends here
