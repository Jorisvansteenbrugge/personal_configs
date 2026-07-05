;;; Config.el --- test                               -*- lexical-binding: t; -*-

;; Copyright (C) 2022  Joris van Steenbrugge

;; Author: Joris van Steenbrugge;;; $DOOMDIR/config.el -*- lexical-binding: t; -*- <jorisvsteenbrugge@protonmail.com>
;; Keywords:

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!

;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
(setq user-full-name "Joris van Steenbrugge"
      user-mail-address "jorisvsteenbrugge@protonmail.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-unicode-font' -- for unicode glyphs
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
(setq doom-font (font-spec :family "Fira Code" :size 11 :weight 'regular))


;; (setq doom-font (font-spec :family "Fira Code" :width 'expanded :size 13.0))
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
(setq doom-theme 'doom-flatwhite)

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!



;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `after!' block, otherwise Doom's defaults may override your settings. E.g.
;;
;;   (after! PACKAGE
;;     (setq x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look up their documentation).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;; Alternatively, use `C-h o' to look up a symbol (functions, variables, faces,
;; etc).
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.

(setq-default fill-column 100)


(after! which-key
  (setq which-key-idle-delay 0.2)
  (which-key-add-key-based-replacements
    "C-c b" "Joris Overview"))


;;(setq-default TeX-master "master") ; All master files called "master"
(map! "<escape>" #'doom/escape)


(use-package! nextflow-mode
  :mode (("\\.nf\\'"             . nextflow-mode)
         ("nextflow\\.config\\'" . nextflow-mode))
  :hook (nextflow-mode . yas-minor-mode)
  :config
  (setq lsp-nextflow-server-file "/Users/jsteenbr/.config/doom/language-server-all.jar")

  ;; Start LSP once, predictably
  (add-hook 'nextflow-mode-hook #'lsp-deferred))

;;(require 'imenu)

(defun joris/nextflow-imenu-regex-create-index ()
  "Imenu index for Nextflow (DSL2) using regexes."
  (imenu--generic-function
   '(("Process"  "^\\s-*process\\s-+\\([A-Za-z0-9_]+\\)\\s-*{" 1)
     ("Workflow" "^\\s-*workflow\\s-+\\([A-Za-z0-9_]+\\)\\s-*{" 1)
     ("Workflow" "^\\s-*workflow\\s-*{" 0) ; unnamed workflow
     ("Include"  "^\\s-*include\\s-+\\(.+?\\)\\s-+from\\s-+['\"].+['\"]" 1)
     ("Def"      "^\\s-*def\\s-+\\([A-Za-z0-9_]+\\)\\s-*(" 1)
     ;; Optional: heuristic for invocations/calls (can be noisy)
     ("Call"     "^\\s-*\\([A-Z][A-Z0-9_]+\\)\\s-*(" 1)
     )))

(defun joris/nextflow-imenu-use-regex ()
  "Force regex-based imenu in Nextflow buffers (disable LSP imenu)."
  ;; Disable LSP's imenu integration just for this buffer
  (when (boundp 'lsp-enable-imenu)
    (setq-local lsp-enable-imenu nil))
  ;; Override imenu index builder
  (setq-local imenu-create-index-function #'joris/nextflow-imenu-regex-create-index)
  ;; Clean cached index so it rebuilds
  (setq-local imenu--index-alist nil))

(add-hook 'nextflow-mode-hook #'joris/nextflow-imenu-use-regex)

(after! lsp-mode
  (defvar joris/lsp-imenu--last-buffer nil)

  (defun joris/lsp-imenu-refresh-on-nextflow-select (&rest _)
    "Refresh LSP imenu when selecting a different Nextflow buffer."
    (when (and (derived-mode-p 'nextflow-mode)
               (bound-and-true-p lsp-mode)
               (not (eq (current-buffer) joris/lsp-imenu--last-buffer)))
      (setq joris/lsp-imenu--last-buffer (current-buffer))
      (ignore-errors (lsp-ui-imenu--refresh))))

  (defun joris/nextflow-enable-local-imenu-refresh-h ()
    "Install a local refresh hook for Nextflow buffers."
    (add-hook 'window-selection-change-functions
              #'joris/lsp-imenu-refresh-on-nextflow-select nil t))

  (add-hook 'nextflow-mode-hook #'joris/nextflow-enable-local-imenu-refresh-h))

(after! lsp-ui
  (defvar joris/lsp-ui-imenu-opened-this-session nil)
  (defvar joris/lsp-ui-imenu-open-timer nil)

  (defun joris/nextflow-open-lsp-ui-imenu-once ()
    "Auto-open lsp-ui-imenu once per session, after LSP is ready."
    (when (and (not joris/lsp-ui-imenu-opened-this-session)
               (derived-mode-p 'nextflow-mode))
      (when (timerp joris/lsp-ui-imenu-open-timer)
        (cancel-timer joris/lsp-ui-imenu-open-timer))
      (setq joris/lsp-ui-imenu-open-timer
            (run-at-time
             0.4 nil
             (lambda ()
               (when (and (not joris/lsp-ui-imenu-opened-this-session)
                          (derived-mode-p 'nextflow-mode)
                          (bound-and-true-p lsp-mode)
                          (fboundp 'lsp-workspaces)
                          (lsp-workspaces))
                 (setq joris/lsp-ui-imenu-opened-this-session t)
                 ;; Enable the mode (no args) and open the window
                 (setq lsp-ui-imenu-mode t)
                 (ignore-errors (lsp-ui-imenu))))))))

  (add-hook 'nextflow-mode-hook #'joris/nextflow-open-lsp-ui-imenu-once))

(after! ibuffer
  (require 'ibuffer)

  (defun joris/ibuffer-pretty-name (buf)
    "Return a nicer display name for BUF for ibuffer."
    (with-current-buffer buf
      (if-let ((f buffer-file-name))
          (let* ((fname  (file-name-nondirectory f))
                 (parent (file-name-nondirectory
                          (directory-file-name (file-name-directory f)))))
            (if (string= fname "main.nf")
                (format "%s/%s" parent fname)
              fname))
        (buffer-name buf))))

  (define-ibuffer-column joris-name
    (:name "Name" :inline t)
    (joris/ibuffer-pretty-name buffer))

  ;; Use our column instead of the default 'name'
  (setq ibuffer-formats
        '((mark modified read-only locked
                " " (joris-name 35 35 :left :elide)
                " " (size 9 -1 :right)
                " " (mode 16 16 :left :elide)
                " " filename-and-process))))

(after! ess

  (defun dtm-ess-modeline-show-busy ()
  "Display spinner if ESS process is busy.
   Ref: `ess--tb-start', https://github.com/seagle0128/doom-modeline/issues/410"
  (setq-local ess-busy-strings (cons "%s" (cdr ess-busy-strings))
              mode-line-process '("["
                                  ess--mode-line-process-indicator
                                  ess--local-mode-line-process-indicator
                                  "]: "
                                  (:eval (nth ess--busy-count ess-busy-strings))
                                  " ")))

  (add-hook! 'ess-r-mode-hook (flycheck-mode -1) )
  (defun joris-insert-rassign ()
    (interactive)
    (insert "<-"))
  (defun joris-insert-pipe ()
    (interactive)
    (insert "%>%"))

  (map! :map ess-r-mode-map
        "C-S-m" #'joris-insert-pipe
        "C-<" #'joris-insert-rassign)
  (map! :map inferior-ess-r-mode-map
        "C-S-m" #'joris-insert-pipe
        "C-<" #'joris-insert-rassign)

   (add-hook! 'inferior-ess-mode-hook
             #'dtm-ess-modeline-show-busy
             (visual-line-mode +1))
)


(after! tex-mode
  (defun joris-insert-itallics ()
    (interactive)
    (insert "\\textit{}"))

  (add-hook! 'LaTeX-mode-hook (auto-fill-mode 1)) ; Enable auto fill mode by default


  (map! :map LaTeX-mode-map
        "C-S-i" #'joris-insert-itallics)
  )


(defun dtm-ibuffer-workspace-filter-groups ()
  "Generate value for `ibuffer-filter-groups' based on perspectives."
  (mapcar #'(lambda (pn) (list pn (cons 'persp pn)))
          (nconc
           (cl-delete persp-nil-name (persp-names-current-frame-fast-ordered)
                      :test 'string=)
           (list persp-nil-name))))




(defun dtm-ibuffer-group-by-workspace-h ()
  "Set the current filter groups to filter by perspective.
Based on `ibuffer-projectile-set-filter-groups' from the ibuffer-projectile package:
https://github.com/purcell/ibuffer-projectile"
  (interactive)
  (setq ibuffer-filter-groups (dtm-ibuffer-workspace-filter-groups))
  (message "persp-ibuffer: grouping buffers by workspace")
  (let ((ibuf (get-buffer "*Ibuffer*")))
    (when ibuf
      (with-current-buffer ibuf
        (pop-to-buffer ibuf)
        (ibuffer-update nil t)))))


(defun dtm-doctor-running-p ()
  "Returns t when the doom doctor CLI is running.
Required because doctor sets `noninteractive' to nil."
  (boundp 'doom-doctor--errors))

(after! ibuffer
  ;; Ref: https://gist.github.com/Bad-ptr/1aca1ec54c3bdb2ee80996eb2b68ad2d#file-persp-mode-ibuffer-groups-el
  (unless (dtm-doctor-running-p)
    (define-ibuffer-filter persp
        "Toggle current view to buffers of current perspective."
      (:description "persp-mode"
       :reader (persp-read-persp nil nil (safe-persp-name (get-frame-persp)) t))
      (cl-find buf (safe-persp-buffers (persp-get-by-name qualifier)))))

 ;; Group buffers based on perspective/workspace
  (add-hook 'ibuffer-hook #'dtm-ibuffer-group-by-workspace-h))

(use-package! good-scroll
  :config
   (good-scroll-mode +1)
  (defun dtm/good-scroll-down-half ()
    (interactive)
    (good-scroll-move (/ (good-scroll--window-usable-height) 2)))


  (defun dtm/good-scroll-up-half ()
    (interactive)
    (good-scroll-move (/ (good-scroll--window-usable-height) -2)))
  (map!
        "C-v" #'dtm/good-scroll-down-half
        "M-v" #'dtm/good-scroll-up-half)

  (setq! good-scroll-duration .25
         good-scroll-algorithm 'good-scroll-linear
         good-scroll-step (round (/ (display-pixel-height) 15)))

  )



;;* Programming Languages
;; General interactive programming buffer settings
(after! comint
  (setq ansi-color-for-comint-mode 'filter
        comint-scroll-to-bottom-on-input t
        comint-scroll-to-bottom-on-output t
        comint-move-point-for-output t)
)




(defun dtm-straight-prioritize (dir)
  "Move straight package DIR to the front of `load-path'."
  (let ((lib-dir (file-name-concat straight-base-dir "straight"
                                   straight-build-dir dir)))
    (when (file-exists-p lib-dir)
      (setq load-path (cons lib-dir (delete lib-dir load-path))))))







;; Make CSV alignment operate on the visible region only.
(defun joris/csv-align-visible ()
  "Align CSV fields in the visible window."
  (interactive)
  (csv-align-fields nil (window-start) (window-end)))

(after! csv-mode
  (map! :map csv-mode-map
        "C-c C-c" #'joris/csv-align-visible))


(defun joris/ibuffer-overview-all ()
  (interactive)
  (require 'ibuffer)
  (ibuffer nil "*Ibuffer*")
  (with-current-buffer "*Ibuffer*"
    (dtm-ibuffer-group-by-workspace-h)
    (ibuffer-update nil t)))

(defun joris/ibuffer-overview-here ()
  (interactive)
  (require 'ibuffer)
  (ibuffer nil "*Ibuffer*")
  (with-current-buffer "*Ibuffer*"
    (dtm-ibuffer-group-by-workspace-h)
    (ibuffer-filter-by-persp (safe-persp-name (get-frame-persp)))
    (ibuffer-update nil t)))


(defun joris/vterm--run (name cmd)
  "Open or reuse vterm buffer NAME and run CMD."
  (require 'vterm)
  (let* ((bufname (format "*vterm:%s*" name))
         (buf (get-buffer bufname)))
    (if (buffer-live-p buf)
        (pop-to-buffer buf)
      (vterm bufname))
    (when (and cmd (not (string-empty-p cmd)))
      (vterm-send-string cmd)
      (vterm-send-return))))

(defun joris/vterm-htop ()
  "Open/reuse a vterm and run htop."
  (interactive)
  (joris/vterm--run "htop" "htop"))

(defun joris/vterm-mequeue ()
  "Open/reuse a vterm and run htop."
  (interactive)
  (joris/vterm--run "ssh" "ssh hpc -T 'mequeue'"))


(defvar joris/overview-map (make-sparse-keymap)
  "Joris prefix map.")
(define-key global-map (kbd "C-c j") joris/overview-map)

(define-key joris/overview-map (kbd "b") #'joris/ibuffer-overview-here)
(define-key joris/overview-map (kbd "B") #'joris/ibuffer-overview-all)
(define-key joris/overview-map (kbd "h") #'joris/vterm-htop)
(define-key joris/overview-map (kbd "q") #'joris/vterm-mequeue)

;; AVY
(map!
        "C-c j c" #'avy-goto-char-2
        "C-c j l" #'avy-goto-line
        "C-c j m" #'consult-mark
        "C-c j M" #'consult-global-mark)


;;* Obsidian
;; Edit an Obsidian vault from Emacs. Wiki-links, backlinks, tags, capture, etc.
(use-package! obsidian
  :config
  ;; Turn Obsidian mode on in every markdown file inside the vault.
  (global-obsidian-mode t)
  ;; Optional: live backlinks side panel (comment out if you don't want it).
  (obsidian-backlinks-mode t)


  :custom
  (obsidian-directory "/Users/jsteenbr/Nextcloud/Documents/KnowledgeBase_w/")
    (obsidian-daily-notes-directory "Daily Notes")
    (markdown-enable-wiki-links t)
    (obsidian-backlinks-panel-width 30)
        ;; Directory holding note templates, if you use them.
    (obsidian-templates-directory "Templates")
        ;; Insert links as full vault paths instead of just the file name.
        ;; obsidian-links-use-vault-path nil
        ;; When following a wiki-link to a missing note, create it in the inbox.
        ;; obsidian-wiki-link-create-file-in-inbox t)



  ;; Inside a vault buffer: follow the wiki-link under point, and jump backlinks.
  (map! :map obsidian-mode-map
        "C-c C-o" #'obsidian-follow-link-at-point
        "C-c C-b" #'obsidian-backlink-jump))

;; Notes prefix nested under your working `C-c j' map, so it can't be shadowed
;; by org/markdown `C-c n' bindings. All commands live under "C-c j n".
(defvar joris/notes-map (make-sparse-keymap)
  "Joris Obsidian/notes prefix map.")
(define-key joris/overview-map (kbd "n") joris/notes-map)

(define-key joris/notes-map (kbd "j") #'obsidian-jump)               ; jump to a note
(define-key joris/notes-map (kbd "r") #'obsidian-jump-back)
(define-key joris/notes-map (kbd "c") #'obsidian-capture)            ; new note in inbox
(define-key joris/notes-map (kbd "d") #'obsidian-daily-note)         ; today's daily note
(define-key joris/notes-map (kbd "s") #'obsidian-search)            ; grep the vault
(define-key joris/notes-map (kbd "l") #'obsidian-insert-wikilink)    ; insert [[wikilink]]
(define-key joris/notes-map (kbd "RET") #'obsidian-follow-link-at-point)
;; (define-key joris/notes-map (kbd "l") #'obsidian-insert-link)        ; insert [md](link)
(define-key joris/notes-map (kbd "m") #'obsidian-move-file)          ; move/rename note
(define-key joris/notes-map (kbd "b") #'obsidian-toggle-backlinks-panel)
(define-key joris/notes-map (kbd "u") #'obsidian-update)            ; rescan vault

(after! which-key
  (which-key-add-key-based-replacements "C-c j n" "Notes/Obsidian"))
