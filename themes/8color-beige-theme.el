;;; 8color-beige-theme.el --- -*- lexical-binding: t; -*-

;; ============================================================================
;;; Vanilla faces
;; ============================================================================
;; The colors are based on f, b, 7 and 0 adjusting grays to brownish.
;; Unspecified faces are handled by the light part of the vanilla theme.
;; ----------------------------------------------------------------------------
(deftheme 8color-beige
  "8 #??? color light theme.\n
| #fed | background      | #210 | default text    |
| #b03 | error/todo      | #cba | shadow/region   |
| #703 | warning/heading | #707 | builtin/link    |
| #370 | success/done    | #037 | comment/tag     |"
  :background-mode 'light
  :kind 'color-scheme
  :family '8color)

(let ((class '((class color) (min-colors 89))))
  (custom-theme-set-faces
   '8color-beige
   ;; ----------------------------------------------------------------------------
   ;; Special faces.
   `(default
     ((,class (:foreground "#210" :background "#fed"))))
   `(error
     ((,class (:background "#b03"))))
   `(warning
     ((,class (:foreground "#703"))))
   `(success
     ((,class (:foreground "#370"))))
   ;; ----------------------------------------------------------------------------
   ;; font-lock.
   `(font-lock-comment-face
     ((,class (:foreground "#037" :slant italic))))
   `(font-lock-string-face
     ((,class (:foreground "#037"))))
   `(font-lock-builtin-face
     ((,class (:foreground "#707"))))
   `(font-lock-type-face
     ((,class (:foreground "#707"))))
   `(font-lock-constant-face
     ((,class (:foreground "#707"))))
   `(font-lock-function-name-face
     ((,class (:foreground "#370"))))
   `(font-lock-variable-name-face
     ((,class (:foreground "#370"))))
   `(font-lock-keyword-face
     ((,class (:foreground "#703"))))
   `(font-lock-number-face
     ((,class (:foreground "#b03"))))
   `(font-lock-warning-face
     ((,class (:underline nil))))
   ;; ----------------------------------------------------------------------------
   ;; Decorations.
   `(vertical-border
     ((,class (:foreground "#cba"))))
   `(scroll-bar
     ((,class (:foreground "#cba"))))
   `(shadow
     ((,class (:foreground "#cba"))))
   `(match
     ((,class (:background "#cba"))))
   `(region
     ((,class (:background "#cba"))))
   `(highlight
     ((,class (:background "#cba"))))
   `(lazy-highlight
     ((,class (:background "#cba"))))
   `(isearch
     ((,class (:foreground "#fed" :background "#210"))))
   `(isearch-fail
     ((,class (:foreground "#210" :background "#703"))))
   `(fringe
     ((,class (:foreground "#cba" :background "#fed"))))
   `(bookmark-face
     ((,class (:foreground "#cba"))))
   `(line-number
     ((,class (:foreground "#cba" :background "#fed" :height .8))))
   `(line-number-current-line
     ((,class (:foreground "#fed" :background "#cba" :weight bold :height .8))))
   `(mode-line
     ((,class (:foreground "#fed" :background "#cba" :box nil :height .8))))
   `(mode-line-inactive
     ((,class (:foreground "#cba" :background "#fed" :box nil :overline t :height .8))))
   `(mode-line-highlight
     ((,class (:box (:line-width 1 :color "#037" :style released-button)))))
   `(tab-bar
     ((,class (:foreground "#cba" :background "#fed" :weight bold :box nil :height .8))))
   `(tab-bar-tab
     ((,class (:foreground "#fed" :background "#cba" :box t))))
   `(tab-bar-tab-inactive
     ((,class (:foreground "#cba" :background "#fed" :box nil))))
   (unless (version<= emacs-version "31.0")
     `(tab-bar-tab-highlight
       ((,class (:box (:line-width 1 :color "#037" :style released-button))))))

   ;; ============================================================================
;;; Org
   ;; ============================================================================
   `(org-document-title
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-1
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-2
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-3
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-4
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-5
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-6
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-7
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-level-8
     ((,class (:foreground "#703" :weight bold :height 1.25))))
   `(org-todo
     ((,class (:foreground "#b03" :height .8))))
   `(org-done
     ((,class (:foreground "#370" :height .8))))
   `(org-headline-done
     ((,class (:foreground "#037"))))
   `(org-ellipsis
     ((,class (:foreground "#037" :weight normal :underline nil :height .8))))
   `(org-document-info-keyword
     ((,class (:foreground "#037" :weight normal :height .8))))
   `(org-special-keyword
     ((,class (:foreground "#037" :weight normal :height .8))))
   `(org-checkbox
     ((,class (:foreground "#037" :background "#fed" :box nil :height .8))))
   `(org-tag
     ((,class (:foreground "#037" :weight normal))))
   `(org-code
     ((,class (:foreground "#707"))))
   `(org-verbatim
     ((,class (:foreground "#707" :box (:line-width 1 :color "#037" :style released-button)))))
   `(org-table
     ((,class (:foreground "#037" :height .8))))
   `(org-formula
     ((,class (:foreground "#037" :height .8))))
   `(org-block
     ((,class (:foreground "#210"))))
   `(org-block-begin-line
     ((,class (:foreground "#707" :height .8))))
   `(org-block-end-line
     ((,class (:foreground "#707"))))
   `(org-drawer
     ((,class (:foreground "#707" :height .8))))
   `(org-priority
     ((,class (:foreground "#707" :height .8))))
   `(org-footnote
     ((,class (:foreground "#707" :underline nil :height .8))))
   `(org-date
     ((,class (:foreground "#707" :underline nil :height .8))))
   `(org-link
     ((,class (:foreground "#707"))))
   ;; ----------------------------------------------------------------------------
   ;; Bullets.
   `(org-superstar-leading
     ((,class (:foreground "#cba" :height .8))))
   `(org-superstar-header-bullet
     ((,class (:foreground "#037" :slant normal :height .8))))
   `(org-superstar-item
     ((,class (:foreground "#703" :height .8))))

   ;; ============================================================================
;;; Agenda
   ;; ============================================================================
   `(header-line
     ((,class (:foreground "#703" :background "#fed" :weight bold :height 1.25))))
   `(org-agenda-structure
     ((,class (:foreground "#703" :background "#fed" :box nil :weight bold :height 1.25))))
   `(org-column
     ((,class (:background "#fed"))))
   `(org-warning
     ((,class (:foreground "#b03"))))
   `(org-agenda-done
     ((,class (:foreground "#037" :slant normal))))
   `(org-time-grid
     ((,class (:foreground "#037"))))
   `(calendar-weekday-header
     ((,class (:foreground "#037"))))
   `(org-agenda-calendar-event
     ((,class (:foreground "#210"))))
   `(org-agenda-clocking
     ((,class (:foreground "#037" :background "#cba"))))
   `(org-agenda-date
     ((,class (:foreground "#707" :background "#fed" :box nil :weight normal))))
   `(org-agenda-date-weekend
     ((,class (:foreground "#707" :background "#fed" :box nil :weight normal :underline nil))))
   `(org-agenda-date-today
     ((,class (:foreground "#037" :background "#fed" :box nil :weight normal :underline nil :slant normal :inverse-video nil))))
   `(org-upcoming-distant-deadline
     ((,class (:foreground "#370"))))
   `(org-upcoming-deadline
     ((,class (:foreground "#370"))))
   `(org-imminent-deadline
     ((,class (:foreground "#703" :weight normal))))
   `(org-scheduled
     ((,class (:foreground "#210"))))
   `(org-scheduled-today
     ((,class (:foreground "#210"))))
   `(org-scheduled-previously
     ((,class (:foreground "#703"))))
   ;; ----------------------------------------------------------------------------
   ;; Habit.
   `(org-habit-clear-face
     ((,class (:foreground "#037" :background "#cba" :weight bold))))
   `(org-habit-clear-future-face
     ((,class (:background "#cba"))))
   `(org-habit-overdue-face
     ((,class (:foreground "#037" :background "#b03" :weight bold))))
   `(org-habit-overdue-future-face
     ((,class (:background "#707"))))
   `(org-habit-alert-face
     ((,class (:foreground "#037" :background "#703" :weight bold))))
   `(org-habit-alert-future-face
     ((,class (:background "#703"))))
   `(org-habit-ready-face
     ((,class (:foreground "#037" :background "#370" :weight bold))))
   `(org-habit-ready-future-face
     ((,class (:background "#370"))))

   ;; ============================================================================
;;; Misc. other packages
   ;; ============================================================================
   `(help-key-binding
     ((,class (:foreground "#210" :background "#cba" :weight bold))))
   `(show-paren-match
     ((,class (:foreground "#210" :background "#cba" :weight bold))))
   `(keycast-key
     ((,class (:foreground "#fed" :background "#cba" :box t :height .8))))
   `(aw-leading-char-face
     ((,class (:foreground "#703" :height 1.0))))
   `(ivy-current-match ; `counsel' use this face.
     ((,class (:foreground "#370" :background "#cba"))))
   `(indent-guide-face
     ((,class (:inherit 'shadow))))
   `(dired-ignored
     ((,class (:foreground "#037"))))
   `(marginalia-documentation
     ((,class (:foreground "#037"))))
   `(corfu-default
     ((,class (:foreground "#cba" :background "#fed"))))
   `(corfu-current
     ((,class (:foreground "#fed" :background "#cba"))))
   `(flyspell-duplicate
     ((,class (:underline (:style wave :color "#703")))))
   `(flyspell-incorrect
     ((,class (:underline (:style wave :color "#b03")))))
   `(rainbow-delimiters-base-error-face
     ((,class (:foreground "#210" :background "#b03" :weight bold))))
   `(rainbow-delimiters-depth-1-face
     ((,class (:foreground "#370"))))
   `(rainbow-delimiters-depth-2-face
     ((,class (:foreground "#703"))))
   `(rainbow-delimiters-depth-3-face
     ((,class (:foreground "#707"))))
   `(tab-line
     ((,class (:foreground "#cba" :background "#fed" :overline t :box nil))))
   `(tab-line-tab ;; active tab in another frame
     ((,class (:box nil :inherit tab-line))))
   `(tab-line-tab-current
     ((,class (:foreground "#fed" :background "#cba" :box nil))))
   `(tab-line-tab-modified
     ((,class (:foreground "#fed" :background "#cba" :box nil))))
   `(tab-line-tab-inactive
     ((,class (:foreground "#cba" :background "#fed" :box nil))))
   `(tab-line-highlight ;; mouseover
     ((,class (:box (:line-width 1 :color "#037" :style released-button)))))))

(custom-theme-set-variables
 '8color-beige
 '(ansi-color-names-vector ["#000" "#f00" "#0f0" "#ff0" "#00f" "#f0f" "#0ff" "#fff"]))

(provide-theme '8color-beige)

;;; 8color-beige-theme.el ends here
