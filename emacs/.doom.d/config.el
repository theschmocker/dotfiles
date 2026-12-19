;;; $DOOMDIR/config.el -*- lexical-binding: t -*-

(require 's)
(require 'f)

;; Personal lisp packages outside of doom's module system
(require 'schmo-lib)
(require 'web-mode-language-triggers)

(setq user-full-name "Jacob"
      user-mail-address "")

(doom-font!
 (:family "MonoLisa Nerd Font" :size 13)
 (:family "MonoLisa" :size 13)
 (:family "Dank Mono" :size 14))

(doom-variable-pitch-font!
 (:family "ETBembo" :size 16)
 (:family "Optima" :size 16)
 (:family "Futura" :size 16)
 (:family "Helvetica" :size 16))

;; prevent janky line numbers in variable-pitch-mode
(custom-set-faces!
  '(line-number-current-line :inherit fixed-pitch)
  '(line-number :inherit fixed-pitch))

(defadvice! schmo/text-scale-mode-face-remap (fn face)
  :around #'face-remap--remap-face
  (when (eq face 'default)
    (dolist (additional-face '(fixed-pitch fixed-pitch-serif variable-pitch))
      (funcall fn additional-face)))
  (funcall fn face))

(setq kanagawa-themes-custom-colors '(;(bg-gutter "#181616")
                                      (vcs-added "#76946A")))
(let* ((bg "#181616")
       (hl-bg (doom-blend "#9e9b93" bg 0.25))
       (hl-line-bg (doom-blend "#9e9b93" bg 0.15)))
  (custom-set-faces!
    ;; '(line-number :background "#181616")
    ;; '(git-gutter:added :background "#76946A")
    ;; '(git-gutter:modified :background "#DCA561")
    `(highlight :foreground nil :background ,hl-bg :weight normal)
    `(hl-line :foreground nil :background ,hl-line-bg :extend t)
    '(lsp-face-highlight-read :underline nil :inherit highlight)))

(setq doom-theme 'kanagawa-dragon)

;; Maximize window on startup
(add-to-list 'default-frame-alist '(fullscreen . maximized))

;; ensures that the doom machinery which sets (persp-parameter '+workspace-project)
;; runs when selecting the initial project after launch
(setq +workspaces-on-switch-project-behavior t)

(defun schmo/frame-title-format ()
  (if-let* ((ws-proj (persp-parameter '+workspace-project)))
      (format "%s | Doom Emacs" (projectile-project-name ws-proj))
    "Doom Emacs"))

(setq frame-title-format '((:eval (schmo/frame-title-format))))

;;; Popups
;;;
;; I have a habit of pressing escape too many times... meaning I keep losing popup buffers.
;; This should make "q" the primary way to close some of them
(set-popup-rules!
  '(("^\\*info" :quit nil :modeline t :size 0.35 :ttl 300)
    ("^\\*helpful" :quit nil :modeline t :size 0.35 :ttl 300)))

(plist-put +popup-defaults :modeline t)


;;; Editor

(setq scroll-margin 4)
(setq hscroll-margin 16)
(setq display-line-numbers-type 'relative)

;; Evil
(setq evil-ex-search-highlight-all nil)
(setq evil-escape-key-sequence "jk")
(setq evil-kill-on-visual-paste nil)

;; disable evil-snipe
(remove-hook 'doom-first-input-hook #'evil-snipe-mode)
(remove-hook 'doom-first-input-hook #'evil-snipe-override-mode) ; fixes stuff like df<Space>

;; Cleverparens
(setq evil-cleverparens-use-s-and-S nil)
(setq evil-cleverparens-use-regular-insert t)
(add-hook! '(emacs-lisp-mode-hook
             lisp-mode-hook
             clojure-mode-hook
             cider-repl-mode-hook
             scheme-mode-hook
             fennel-mode-hook)
           #'evil-cleverparens-mode)
;; Avy
(setq avy-keys '(?j ?k ?f ?d ?l ?h ?g ?s ?a))
(map! (:n "s" (lambda ()
                (interactive)
                (dlet ((avy-all-windows 't))
                  (call-interactively #'avy-goto-char-2)))))

;;; Normal mode / leader mappings

(defun schmo/project-find-file (&optional in-buffer-project)
  (interactive "P")
  (if in-buffer-project
      (call-interactively 'projectile-find-file)
    (let ((projectile-project-root (persp-parameter '+workspace-project)))
      (call-interactively 'projectile-find-file))))

(defun schmo/workspace-switch-to ()
  "Wraps `+workspace/switch-to', removing the current workspace"
  (interactive)
  (let ((orig (symbol-function '+workspace-list-names)))
    (cl-letf (((symbol-function '+workspace-list-names) (lambda ()
                                                          (cl-remove (persp-name (get-current-persp))
                                                                     (funcall orig)))))
      (call-interactively '+workspace/switch-to))))

(map! :leader
      :desc "Find file in project" "SPC" 'schmo/project-find-file
      ;; Swapped from defaults
      :desc "M-x" ";" 'execute-extended-command
      :desc "Eval expression" ":" (lambda (arg)
                                    (interactive (list current-prefix-arg))
                                    (if arg
                                        (eval-expression (read--expression "Eval: ") t)
                                      (call-interactively #'pp-eval-expression)))
      :desc "Search History" "\"" (lambda ()
                                    (interactive)
                                    (vertico-repeat t))

      (:prefix "o"
               (:desc "Open link at point" "l" #'link-hint-open-link-at-point))

      (:prefix "c"
       :desc "Jump to references" "f" #'+lookup/references
       :desc "Format buffer/region" "F" #'+format/region-or-buffer
       "D" nil)

      (:prefix "w"
               ("w" 'ace-window)
               ("-" #'schmo/window-resize/body "Interactive Resize")

               ;; swap default o bindings
               ("o" 'delete-other-windows)
               ("C-o" 'doom/window-enlargen)

               ;; swap default split bindings
               ("v" '+evil/window-vsplit-and-follow)
               ("V" 'evil-window-vsplit)
               ("s" '+evil/window-split-and-follow)
               ("S" 'evil-window-split))

      (:prefix "g"
               ("B" nil)
               (:desc "Blame" "b" 'magit-blame-addition)
               (:prefix ("c" . "create/checkout")
                        ("o" 'magit-branch-checkout)))

      (:prefix "b"
               ("b" 'switch-to-buffer)
               ("B" nil)
               ("w" '+vertico/switch-workspace-buffer))

      (:prefix "i"
               (:prefix ("n" . "number")
                        (:desc "Relative units" "r" 'schmo/insert-relative-units)))
      (:prefix "p"
               "D" #'projectile-remove-known-project
               "d" #'project-find-dir)
      (:prefix "TAB"
               ;; swapped from doom default
               (:desc "Switch workspace" "TAB" 'schmo/workspace-switch-to)
               (:desc "Display tab bar" "." #'+workspace/display))
      (:prefix ("l" . "llm")
               (:desc "Add text to LLM context" "a" #'gptel-add)
               (:desc "Explain item or selection" "e" #'gptel-quick)
               (:desc "Add file to LLM context" "f" #'gptel-add-file)
               (:desc "Open gptel chat buffer" "l" #'gptel)
               (:desc "Send text before ~(point)~ (or selection)" "s" #'gptel-send)
               (:desc "Open configuration menu for gptel" "m" #'gptel-menu)
               (:desc "Rewrite, refactor, or change the selected region" "r" #'gptel-rewrite)
               (:desc "Limit context to Org heading" "o" #'gptel-org-set-topic)
               (:desc "Store gptel config as org properties" "O" #'gptel-org-set-properties)))

(map!
 (:map ctl-x-map
       (:desc "project" "p" project-prefix-map)))

(map!
 (:localleader
  :mode (diff-mode magit-diff-mode)
  :desc "Show side-by-side diff" "d" #'diffview-current))

;; Make maps like q and l work in diffview-mode
(add-hook 'diffview-mode-hook (lambda (&rest _)
                                (evil-make-overriding-map diffview--mode-map 'normal t)
                                (evil-normalize-keymaps)))

(map!
 :map sly-mrepl-mode-map
 :n "gh" 'sly-describe-symbol)

(map!
 :map lisp-mode-map
 :n "gh" 'sly-describe-symbol
 (:localleader
  (:prefix "e"
   :desc "Evaluate defun" "d" 'sly-eval-defun)))

(map!
 :map emacs-lisp-mode-map
 :localleader
 (:prefix "e"
          ("p" 'eval-print-last-sexp)))

;;; LSP
(after! lsp-mode
  (setq lsp-warn-no-matched-clients nil)
  (add-to-list 'lsp-language-id-configuration '(".*\\.twig$" . "html"))

  (setq lsp-semantic-tokens-enable t)
  (setq lsp-eldoc-enable-hover nil)
  (setq lsp-auto-execute-action nil)
  (setq lsp-enable-indentation nil)
  (lsp-register-custom-settings '(("eslint.rules.customizations" (vector (list :rule "prettier*"
                                                                               :severity "off"))))))

;; Register plugins with lsp-ts-plugin-manager
(after! lsp-mode
  (require 'lsp-javascript)
  (require 'lsp-ts-plugin-manager)
  (lsp-ts-plugin-manager-register
   (lsp-ts-plugin-manager-plugin
    :name 'typescript-styled-plugin
    :activation-fn #'schmo/project-has-styled-components-p
    :package "typescript-styled-plugin"))

  (lsp-ts-plugin-manager-register
   (lsp-ts-plugin-manager-plugin
    :name 'typescript-svelte-plugin
    :activation-fn #'schmo/svelte-project-p
    :package "typescript-svelte-plugin"
    :dependency-of 'svelte-language-server)))

(after! lsp-ui
  (setq lsp-ui-doc-max-width 100
        lsp-ui-doc-max-height 13
        lsp-ui-doc-delay 0
        lsp-signature-render-documentation nil
        lsp-ui-doc-include-signature t))

(map! (:n "gh" 'schmo/lsp-glance-or-lookup))
(defun schmo/lsp-glance-or-lookup ()
  "If lsp-mode is enabled, then show LSP documentation. Fall back to
+lookup/documentation"
  (interactive)
  (if (bound-and-true-p lsp-mode)
      ;; if hover doc is already visible, then open and focus a help buffer. similar to how
      ;; vim.lsp.buf.hover neovim will focus the hover popup when called twice
      (if (lsp-ui-doc--frame-visible-p)
          (lsp-describe-thing-at-point)
        (lsp-ui-doc-glance))
    (call-interactively #'+lookup/documentation)))

;; Not sure why lsp-mode doesn't respect this variable
(setq lsp-eslint-auto-fix-on-save t)
(advice-add 'lsp--before-save :before
            (lambda ()
              (when lsp-eslint-auto-fix-on-save
                (dlet ((lsp-auto-execute-action t))
                  (lsp-eslint-fix-all)))))


;; Copied from lsp-mode docs to fix some workspace folder weirdness
(advice-add 'lsp :before (lambda (&rest _args) (eval '(setf (lsp-session-server-id->folders (lsp-session)) (ht)))))

;;; Which key
(setq which-key-idle-delay 0.25)
(setq doom-leader-alt-key "M-RET")

;;; Completion
(setq completion-ignore-case t)

(use-package! fussy
  :config
  (setq fussy-filter-fn 'fussy-filter-flex))

(defun schmo/+vertico-orderless-dispatch (pattern _index _total)
  "Orderless dispatch which swaps % and ~ from DOOM's
`+vertico-orderless-dispatch'. I'm more likely to use `orderless-flex', so I
want it on a key that's easier to hit"
  (cond
   ;; Character folding
   ((string-prefix-p "~" pattern) `(char-fold-to-regexp . ,(substring pattern 1)))
   ((string-suffix-p "~" pattern) `(char-fold-to-regexp . ,(substring pattern 0 -1)))
   ;; Flex matching
   ((string-prefix-p "%" pattern) `(orderless-flex . ,(substring pattern 1)))
   ((string-suffix-p "%" pattern) `(orderless-flex . ,(substring pattern 0 -1)))))

(after! orderless
  (add-to-list 'orderless-style-dispatchers #'schmo/+vertico-orderless-dispatch)
  ;; fall back on fussy for automatic fuzzy matching if I get lazy using orderless
  (setq completion-styles '(fussy orderless basic)))

;; I have no use for the default C-o mapping
(map! :i "C-o" #'completion-at-point)

(map! :after corfu
      :map corfu-map
      (:gi "C-y" #'corfu-insert)
      (:gi "C-g" #'corfu-quit)
      (:gi "TAB" nil)
      (:gi "<tab>" nil)
      (:gi "<backtab>" nil)
      (:gi "S-TAB" nil))

(setq +corfu-want-ret-to-confirm 'minibuffer)
(add-hook! 'corfu-mode-hook (setq-local completion-styles '(fussy orderless basic)))

(defun schmo/cape-same-project-buffers ()
  (cape--buffer-list
   (lambda (buf)
     (string= projectile-project-root
              (with-current-buffer buf
                projectile-project-root)))))

(after! cape
  (setq cape-dabbrev-buffer-function #'schmo/cape-same-project-buffers))

;;; Web Mode

;; TODO: do I still need these with vue-ts-mode?
(def-project-mode! vue-minor-mode
  :match "\\.vue$")

(def-project-mode! vue-script-mode
  :match "\\.\\(js\\|ts\\)$"
  :when (schmo/vue-project-p (locate-dominating-file "." "package.json")))

(set-yas-minor-mode! 'vue-script-mode)
(set-yas-minor-mode! 'vue-minor-mode)

(add-hook 'vue-minor-mode-hook (lambda ()
                                 (treesit-parser-create 'vue)))

(add-to-list 'web-mode-language-triggers-yas-extra-mode-alist '("typescript" vue-script-mode))

(defun schmo/unset-vue-web-mode-padding ()
  (setq-local web-mode-part-padding nil)
  (setq-local web-mode-script-padding nil)
  (setq-local web-mode-style-padding nil))

(add-hook 'vue-minor-mode-hook #'schmo/unset-vue-web-mode-padding)

(defadvice! schmo/after-editorconfig-set-indentation (&rest _)
  "Override "
  :after #'editorconfig-set-indentation
  (when vue-minor-mode
    (schmo/unset-vue-web-mode-padding)))

(add-hook 'web-mode-hook 'web-mode-language-triggers-mode)

(defun schmo/svelte-web-mode-padding ()
  ;; need to figure out what the actual conflict is
  (run-with-timer 0.1 nil (lambda ()
                            (when (string= web-mode-engine "svelte")
                              (setq-local web-mode-part-padding 4)
                              (setq-local web-mode-script-padding 4)
                              (setq-local web-mode-style-padding 4)))))

(add-hook 'web-mode-hook 'schmo/svelte-web-mode-padding)

(after! web-mode
  ;; doom modifies web-mode's autopairs to avoid conflict with smart parens,
  ;; but it doesn't remove whitespace from the closing portion. In Vue (for example),
  ;; this leads to this being inserted: {{ |  }}, when this is desired: {{ | }}
  ;; just disabling web-modes auto-pairing altogether for now; smartparens covers
  ;; most of my needs
  (setq web-mode-enable-auto-pairing nil))

(setq emmet-indent-after-insert nil)
;; Something about emmet-expand-yas breaks undo... just use emmet-expand-line instead
(advice-add 'emmet-expand-yas :override 'emmet-expand-line)

(add-hook! 'emmet-mode-hook
  (map! :map emmet-mode-keymap
        "<tab>" nil
        "C-h ," #'emmet-expand-line))

(after! yasnippet
  ;; breaks undo
  (setq yas-snippet-revival nil)
  (define-key yas-minor-mode-map (kbd "<tab>") nil)
  (define-key yas-minor-mode-map (kbd "TAB") nil)
  ;; I wish there were a better way to disable doom's smart tab binding,
  ;; but this works.
  (map! :i [tab] nil))

(map! ;; expand snippets with C-l instead
      :gni "C-l" (cmds! (and (modulep! :editor snippets)
                             (yas-maybe-expand-abbrev-key-filter 'yas-expand))
                        #'yas-expand))

;;; Misc

(setq whitespace-global-modes nil)
(advice-add #'+whitespace-highlight-incorrect-indentation-h :override #'ignore)

(after! magit
  (setq git-commit-style-convention-checks
        (remove 'overlong-summary-line git-commit-style-convention-checks)))

(map! :leader
      :prefix "t"
      "w" #'whitespace-mode
      "W" #'visual-line-mode)

(setq show-paren-context-when-offscreen 'overlay)

;; consider these symbols to be parts of words in lisp modes
(let ((word-characters (list ?- ?: ?? ?/ ?+))
      (modes '(emacs-lisp-mode lisp-mode clojure-mode scheme-mode)))
  (dolist (mode modes)
    (let* ((mode-name (symbol-name mode))
           (hook (intern (concat mode-name "-hook")))
           (syntax-table-sym (intern (concat mode-name "-syntax-table"))))
      (add-hook hook (lambda ()
                       (dolist (char word-characters)
                         (modify-syntax-entry char "w" (symbol-value syntax-table-sym))))))))

(setq doom-themes-treemacs-enable-variable-pitch nil)

(defhydra schmo/window-resize nil
  "Window Resize"
  ("h" #'evil-window-decrease-width "Decrease Width")
  ("j" #'evil-window-increase-height "Increase Height")
  ("k" #'evil-window-decrease-height "Decrease Height")
  ("l" #'evil-window-increase-width "Increase Width")
  ("=" #'balance-windows "Balance"))

;; TODO I think broken since consolidation of elisp-demos into the helpful fork
;; helpful-demos.org doesn't get a link in the build dir, so the default path doesn't work.
;; Not quite sure why this wasn't an issue with the elisp-demos package. A rough hypothesis:
;; has to do with straight.el's file inclusion behavior. maybe because elisp-demos.org shares
;; a prefix with an included el package file (elisp-demos.el), it was included, implicitly.
(after! helpful
  (add-to-list 'helpful-demos-files
               (file-name-concat straight-base-dir "repos" "helpful" "helpful-demos.org")))

(after! docker
  (when (executable-find "podman")
    (setq docker-command "podman")
    (aio-defun schmo/docker-volume-dired (name)
      "Enter `dired' in the volume named NAME.

This is a copy of `docker-volume-dired' without the /sudo:: TRAMP prefix."
      (interactive (list (docker-volume-read-name)))
      (let ((path (s-trim-right (aio-await (docker-run-docker-async "inspect" "-f" "\"{{ .Mountpoint }}\"" name)))))
        (dired path)))
    (advice-add 'docker-volume-dired :override 'schmo/docker-volume-dired)))

;;; CSS

(defun schmo/insert-relative-units (val &optional arg)
  "Inserts `val' relative to some base number for use with relative units in
CSS. If `arg' is non-nil, then prompts for a base. Base defaults to 16."
  (interactive (list (read-number "Value: ")
                     current-prefix-arg))
  (let ((base (float (if arg
                         (read-number "Base: ")
                       16))))
    (when (<= base 0)
      (error "Base must be greater than 0"))
    (let ((res (schmo/print-float-with-max-places (/ val base) 4)))
      ;; If in normal mode and the point visual covers a space, I want the
      ;; relative units to be inserted at the next position.
      ;; Typical CSS example:
      ;; line-height:❚;
      ;; should become
      ;; line-height: 0.75❚ (where cursor covers the semicolon)
      ;; But if I'm in insert mode, I still want this:
      ;; line-height: |;
      ;; to become
      ;; line-height: 0.75|;
      (when (and evil-normal-state-minor-mode
                 (= 32 (char-after))
                 (not (= (point) (point-at-eol))))
        (goto-char (+ 1 (point))))
      (insert (if (s-ends-with? ".0" res)
                  (s-replace ".0" "" res)
                res)))))

;;; org

(setq org-directory "~/org/")
(add-to-list 'org-modules 'ol-info)

(add-hook! 'doom-docs-mode-hook (org-fold-show-all))

;;; better-jumper

(advice-add 'avy-action-goto :around #'doom-set-jump-maybe-a)


;;; Tree-sitter

(setq treesit-font-lock-level 4)

(setq treesit-language-source-alist
      '((css "https://github.com/tree-sitter/tree-sitter-css")
        (html "https://github.com/tree-sitter/tree-sitter-html")
        (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
        (json "https://github.com/tree-sitter/tree-sitter-json")
        (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
        (yaml "https://github.com/ikatyang/tree-sitter-yaml")
        (vue "https://github.com/ikatyang/tree-sitter-vue")
        (rust "https://github.com/tree-sitter/tree-sitter-rust")))

(add-to-list 'auto-mode-alist '("\\.json\\'" . json-ts-mode))
(add-to-list 'auto-mode-alist '("\\.js\\'" . js-ts-mode))
(add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))

(setq typescript-ts-mode-indent-offset 4)
(add-hook 'typescript-ts-base-mode-hook (lambda ()
                                          (setq-local comment-multi-line t)
                                          (when indent-tabs-mode
                                            (setq-local typescript-ts-mode-indent-offset tab-width))))

(defface font-lock-constructor-face
  '((t . (:inherit font-lock-function-name-face
          :slant italic)))
  "Face for constructors.")

(autoload 'treesit-additional-font-lock-rules "treesit-additional-font-lock-rules")
(after! treesit
  (cl-loop for (mode . feature) in '((typescript-ts-mode . identifier)
                                     (vue-ts-mode . vue-typescript-identifier))
           do (apply #'treesit-additional-font-lock-rules
                     mode
                     `(:language typescript
                       :feature ,feature
                       :override t
                       ((undefined) @font-lock-builtin-face
                        (predefined_type) @font-lock-builtin-face
                        (new_expression
                         constructor: (identifier) @font-lock-constructor-face)
                        (assignment_expression
                         left: (identifier) @font-lock-variable-name-face)
                        (member_expression
                         object: (identifier) @font-lock-type-face
                         (:match "^[[:upper:]].*" @font-lock-type-face))
                        (type_parameters
                         ["<" ">"] @font-lock-bracket-face)
                        (type_arguments
                         ["<" ">"] @font-lock-bracket-face)))))

  (treesit-additional-font-lock-rules 'json-ts-mode
    :language 'json
    :feature 'pair
    :override t
    '((object
       (pair
        key: (string "\"" @font-lock-bracket-face)))
      ;; special coloring for top level object keys
      (document
       (object
        (pair
         key: (string
               (string_content) @font-lock-keyword-face)))))))

(add-hook 'typescript-ts-mode-local-vars-hook #'lsp! 'append)
(add-hook 'tsx-ts-mode-local-vars-hook #'lsp! 'append)
(add-hook 'js-ts-mode-local-vars-hook #'lsp! 'append)

(autoload 'jsx-ts-extras-auto-close-mode "jsx-ts-extras")
(add-hook 'tsx-ts-mode-hook #'jsx-ts-extras-auto-close-mode)
(autoload 'jsx-ts-extras-auto-open-tag-mode "jsx-ts-extras")
(add-hook 'tsx-ts-mode-hook #'jsx-ts-extras-auto-open-tag-mode)
(add-hook 'tsx-ts-mode-hook
            (lambda ()
              (when (require 'emmet-mode nil t)
                (emmet-mode 1))))

(autoload 'jsx-ts-extras-element-match "jsx-ts-extras")
(advice-add 'jsx-ts-extras-element-match :around #'doom-set-jump-maybe-a)
(map!
   :mode tsx-ts-mode
   (:localleader
    :desc "Go to matching element tag" "m" #'jsx-ts-extras-element-match))

;;; gptel

(defun schmo/set-default-transient-display-locally ()
  (setq-local transient-display-buffer-action
              '(display-buffer-in-side-window
                (side . bottom)
                (dedicated . t)
                (inhibit-same-window . t))))

(after! gptel
  (setq gptel-api-key nil
        gptel-model 'default
        gptel-backend (gptel-make-openai "llm-chat"
                        :stream t
                        :protocol "http"
                        :host "localhost:8080/llamacpp"
                        :request-params (list :reasoning_format "auto")
                        :models '(default)))
  (set-popup-rule!
    (lambda (bname _action)
      (and (null gptel-display-buffer-action)
           (buffer-local-value 'gptel-mode (get-buffer bname))))
    :select t
    :size 0.4
    :quit nil
    :ttl nil)

  (add-hook 'gptel-mode-hook 'schmo/set-default-transient-display-locally))
