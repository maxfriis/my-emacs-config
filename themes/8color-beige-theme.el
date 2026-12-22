;;; 8color-beige-theme.el --- -*- lexical-binding: t; -*-

;; ============================================================================
;;; Vanilla faces
;; ============================================================================
;; The colors are based on f, b, 7 and 0 adjusting grays to brownish.
;; Unspecified faces are handled by the light part of the vanilla theme.
;; ----------------------------------------------------------------------------
(deftheme 8color-beige
  "8 #??? color light theme.\n
| #fed | background      | #432 | default text    |
| #987 | shadow/region   | #090 | comment/tag     |
| #00f | success/done    | #f00 | error/todo      |
| #840 | builtin/link    | #b0f | warning/heading |"
  :background-mode 'light
  :kind 'color-scheme
  :family '8color)

(let ((class '((class color) (min-colors 89))))
  (custom-theme-set-faces
   '8color-beige
   ;; ----------------------------------------------------------------------------
   ;; Special faces.
   `(default
     ((,class (:foreground "#432" :background "#fed"))))
   `(error
     ((,class (:background "#f00"))))
   `(warning
     ((,class (:foreground "#b0f"))))
   `(success
     ((,class (:foreground "#00f"))))
   ;; ----------------------------------------------------------------------------
   ;; font-lock.
   `(font-lock-comment-face
     ((,class (:foreground "#090" :slant italic))))
   `(font-lock-string-face
     ((,class (:foreground "#090"))))
   `(font-lock-builtin-face
     ((,class (:foreground "#840"))))
   `(font-lock-type-face
     ((,class (:foreground "#840"))))
   `(font-lock-constant-face
     ((,class (:foreground "#840"))))
   `(font-lock-function-name-face
     ((,class (:foreground "#00f"))))
   `(font-lock-variable-name-face
     ((,class (:foreground "#00f"))))
   `(font-lock-keyword-face
     ((,class (:foreground "#b0f"))))
   `(font-lock-number-face
     ((,class (:foreground "#f00"))))
   `(font-lock-warning-face
     ((,class (:underline nil))))
   ;; ----------------------------------------------------------------------------
   ;; Decorations.
   `(vertical-border
     ((,class (:foreground "#987"))))
   `(scroll-bar
     ((,class (:foreground "#987"))))
   `(shadow
     ((,class (:foreground "#987"))))
   `(match
     ((,class (:background "#987"))))
   `(region
     ((,class (:background "#987"))))
   `(highlight
     ((,class (:background "#987"))))
   `(lazy-highlight
     ((,class (:background "#987"))))
   `(isearch
     ((,class (:foreground "#fed" :background "#432"))))
   `(isearch-fail
     ((,class (:foreground "#210" :background "#b0f"))))
   `(fringe
     ((,class (:foreground "#987" :background "#fed"))))
   `(bookmark-face
     ((,class (:foreground "#987"))))
   `(line-number
     ((,class (:foreground "#987" :background "#fed" :height .8))))
   `(line-number-current-line
     ((,class (:foreground "#fed" :background "#987" :weight bold :height .8))))
   `(mode-line
     ((,class (:foreground "#fed" :background "#987" :box nil :height .8))))
   `(mode-line-inactive
     ((,class (:foreground "#987" :background "#fed" :box nil :overline t :height .8))))
   `(mode-line-highlight
     ((,class (:box (:line-width 1 :color "#090" :style released-button)))))
   `(tab-bar
     ((,class (:foreground "#987" :background "#fed" :weight bold :box nil :height .8))))
   `(tab-bar-tab
     ((,class (:foreground "#fed" :background "#987" :box t))))
   `(tab-bar-tab-inactive
     ((,class (:foreground "#987" :background "#fed" :box nil))))
   (unless (version<= emacs-version "31.0")
     `(tab-bar-tab-highlight
       ((,class (:box (:line-width 1 :color "#090" :style released-button))))))

   ;; ============================================================================
;;; Org
   ;; ============================================================================
   `(org-document-title
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-1
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-2
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-3
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-4
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-5
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-6
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-7
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-level-8
     ((,class (:foreground "#b0f" :weight bold :height 1.25))))
   `(org-todo
     ((,class (:foreground "#f00" :height .8))))
   `(org-done
     ((,class (:foreground "#00f" :height .8))))
   `(org-headline-done
     ((,class (:foreground "#090"))))
   `(org-ellipsis
     ((,class (:foreground "#090" :weight normal :underline nil :height .8))))
   `(org-document-info-keyword
     ((,class (:foreground "#090" :weight normal :height .8))))
   `(org-special-keyword
     ((,class (:foreground "#090" :weight normal :height .8))))
   `(org-checkbox
     ((,class (:foreground "#090" :background "#fed" :box nil :height .8))))
   `(org-tag
     ((,class (:foreground "#090" :weight normal))))
   `(org-code
     ((,class (:foreground "#840"))))
   `(org-verbatim
     ((,class (:foreground "#840" :box (:line-width 1 :color "#090" :style released-button)))))
   `(org-table
     ((,class (:foreground "#090" :height .8))))
   `(org-formula
     ((,class (:foreground "#090" :height .8))))
   `(org-block
     ((,class (:foreground "#432"))))
   `(org-block-begin-line
     ((,class (:foreground "#840" :height .8))))
   `(org-block-end-line
     ((,class (:foreground "#840"))))
   `(org-drawer
     ((,class (:foreground "#840" :height .8))))
   `(org-priority
     ((,class (:foreground "#840" :height .8))))
   `(org-footnote
     ((,class (:foreground "#840" :underline nil :height .8))))
   `(org-date
     ((,class (:foreground "#840" :underline nil :height .8))))
   `(org-link
     ((,class (:foreground "#840"))))
   ;; ----------------------------------------------------------------------------
   ;; Bullets.
   `(org-superstar-leading
     ((,class (:foreground "#987" :height .8))))
   `(org-superstar-header-bullet
     ((,class (:foreground "#090" :slant normal :height .8))))
   `(org-superstar-item
     ((,class (:foreground "#b0f" :height .8))))

   ;; ============================================================================
;;; Agenda
   ;; ============================================================================
   `(header-line
     ((,class (:foreground "#b0f" :background "#fed" :weight bold :height 1.25))))
   `(org-agenda-structure
     ((,class (:foreground "#b0f" :background "#fed" :box nil :weight bold :height 1.25))))
   `(org-column
     ((,class (:background "#fed"))))
   `(org-warning
     ((,class (:foreground "#f00"))))
   `(org-agenda-done
     ((,class (:foreground "#090" :slant normal))))
   `(org-time-grid
     ((,class (:foreground "#090"))))
   `(calendar-weekday-header
     ((,class (:foreground "#090"))))
   `(org-agenda-calendar-event
     ((,class (:foreground "#432"))))
   `(org-agenda-clocking
     ((,class (:foreground "#090" :background "#987"))))
   `(org-agenda-date
     ((,class (:foreground "#840" :background "#fed" :box nil :weight normal))))
   `(org-agenda-date-weekend
     ((,class (:foreground "#840" :background "#fed" :box nil :weight normal :underline nil))))
   `(org-agenda-date-today
     ((,class (:foreground "#090" :background "#fed" :box nil :weight normal :underline nil :slant normal :inverse-video nil))))
   `(org-upcoming-distant-deadline
     ((,class (:foreground "#00f"))))
   `(org-upcoming-deadline
     ((,class (:foreground "#00f"))))
   `(org-imminent-deadline
     ((,class (:foreground "#b0f" :weight normal))))
   `(org-scheduled
     ((,class (:foreground "#432"))))
   `(org-scheduled-today
     ((,class (:foreground "#432"))))
   `(org-scheduled-previously
     ((,class (:foreground "#b0f"))))
   ;; ----------------------------------------------------------------------------
   ;; Habit.
   `(org-habit-clear-face
     ((,class (:foreground "#090" :background "#987" :weight bold))))
   `(org-habit-clear-future-face
     ((,class (:background "#987"))))
   `(org-habit-overdue-face
     ((,class (:foreground "#090" :background "#f00" :weight bold))))
   `(org-habit-overdue-future-face
     ((,class (:background "#840"))))
   `(org-habit-alert-face
     ((,class (:foreground "#090" :background "#b0f" :weight bold))))
   `(org-habit-alert-future-face
     ((,class (:background "#b0f"))))
   `(org-habit-ready-face
     ((,class (:foreground "#090" :background "#00f" :weight bold))))
   `(org-habit-ready-future-face
     ((,class (:background "#00f"))))

   ;; ============================================================================
;;; Misc. other packages
   ;; ============================================================================
   `(help-key-binding
     ((,class (:foreground "#432" :background "#987" :weight bold))))
   `(show-paren-match
     ((,class (:foreground "#432" :background "#987" :weight bold))))
   `(keycast-key
     ((,class (:foreground "#fed" :background "#987" :box t :height .8))))
   `(aw-leading-char-face
     ((,class (:foreground "#b0f" :height 1.0))))
   `(ivy-current-match ; `counsel' use this face.
     ((,class (:foreground "#00f" :background "#987"))))
   `(indent-guide-face
     ((,class (:inherit 'shadow))))
   `(dired-ignored
     ((,class (:foreground "#090"))))
   `(marginalia-documentation
     ((,class (:foreground "#090"))))
   `(corfu-default
     ((,class (:foreground "#987" :background "#fed"))))
   `(corfu-current
     ((,class (:foreground "#fed" :background "#987"))))
   `(flyspell-duplicate
     ((,class (:underline (:style wave :color "#b0f")))))
   `(flyspell-incorrect
     ((,class (:underline (:style wave :color "#f00")))))
   `(rainbow-delimiters-base-error-face
     ((,class (:foreground "#432" :background "#f00" :weight bold))))
   `(rainbow-delimiters-depth-1-face
     ((,class (:foreground "#00f"))))
   `(rainbow-delimiters-depth-2-face
     ((,class (:foreground "#b0f"))))
   `(rainbow-delimiters-depth-3-face
     ((,class (:foreground "#840"))))
   `(tab-line
     ((,class (:foreground "#987" :background "#fed" :overline t :box nil))))
   `(tab-line-tab ;; active tab in another frame
     ((,class (:box nil :inherit tab-line))))
   `(tab-line-tab-current
     ((,class (:foreground "#fed" :background "#987" :box nil))))
   `(tab-line-tab-modified
     ((,class (:foreground "#fed" :background "#987" :box nil))))
   `(tab-line-tab-inactive
     ((,class (:foreground "#987" :background "#fed" :box nil))))
   `(tab-line-highlight ;; mouseover
     ((,class (:box (:line-width 1 :color "#090" :style released-button)))))))

(custom-theme-set-variables
 '8color-beige
 '(ansi-color-names-vector ["#000" "#f00" "#0f0" "#ff0" "#00f" "#f0f" "#0ff" "#fff"]))

(provide-theme '8color-beige)

;;; 8color-beige-theme.el ends here
