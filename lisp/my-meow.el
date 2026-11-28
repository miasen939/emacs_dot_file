;;; my-meow.el --- meow keymap scheme -*- no-byte-compile: t; lexical-binding: t; -*-

;;; Commentary:

;; 
;;

;;; Code:
;; ==========================================
;; Meow Configuration
;; ==========================================


(use-package meow
  :ensure t
  :demand t
   :config
  (defun meow-setup ()
  (setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)
  (meow-motion-define-key
   '("j" . meow-next)
   '("k" . meow-prev)
   '("<escape>" . ignore)
   ;; '("<escape>" . meow-cancel-selection)
   '("C-z" . my/meow-toggle-normal-motion))
  
  (setq meow-mode-state-list
      '((dired-mode . motion)
        (help-mode . normal)
        (Info-mode . normal)
        (compilation-mode . normal)
        (magit-mode . motion)))


  (defun my/meow-toggle-normal-motion ()
  "在 Meow 的 normal 和 motion 状态之间切换。"
  (interactive)
  (if (meow-motion-mode-p)
      (meow-normal-mode 1)
    (meow-motion-mode 1)))
  
  (meow-normal-define-key
   '("0" . meow-expand-0)
   '("9" . meow-expand-9)
   '("8" . meow-expand-8)
   '("7" . meow-expand-7)
   '("6" . meow-expand-6)
   '("5" . meow-expand-5)
   '("4" . meow-expand-4)
   '("3" . meow-expand-3)
   '("2" . meow-expand-2)
   '("1" . meow-expand-1)
   '("-" . negative-argument)
   '(";" . meow-reverse)
   '("," . meow-inner-of-thing)
   '("." . meow-bounds-of-thing)
   '("[" . meow-beginning-of-thing)
   '("]" . meow-end-of-thing)
   '("a" . meow-append)
   '("A" . meow-open-below)
   '("b" . meow-back-word)
   '("B" . meow-back-symbol)
   '("c" . meow-change)
   '("d" . meow-kill)
   '("D" . meow-backward-delete)
   '("e" . meow-next-word)
   '("E" . meow-next-symbol)
   '("f" . meow-find)
   ;; '("g" . meow-cancel-selection)
   ;; '("G" . meow-grab)
   '("h" . meow-left)
   '("H" . meow-left-expand)
   '("i" . meow-insert)
   '("I" . meow-open-above)
   '("j" . meow-next)
   '("J" . meow-next-expand)
   '("k" . meow-prev)
   '("K" . meow-prev-expand)
   '("l" . meow-right)
   '("L" . meow-right-expand)
   '("m" . meow-join)
   '("n" . meow-search)
   '("o" . meow-block)
   '("O" . meow-to-block)
   '("p" . meow-yank)
   '("q" . meow-quit)
   '("Q" . meow-goto-line)
   '("r" . meow-replace)
   '("R" . meow-swap-grab)
   '("s" . meow-kill)
   '("t" . meow-till)
   '("u" . meow-undo)
   '("U" . meow-undo-in-selection)
   '("v" . meow-visit)
   '("w" . meow-mark-word)
   '("W" . meow-mark-symbol)
   '("x" . meow-line)
   '("X" . meow-goto-line)
   '("y" . meow-save)
   '("Y" . meow-sync-grab)
   '("z" . meow-pop-selection)
   '("'" . repeat)
   ;; '("<escape>" . ignore)               

   
)
  
  
  (define-key meow-normal-state-keymap (kbd "SPC") nil)
  (define-key meow-motion-state-keymap (kbd "SPC") nil)

  
    
  )

  (meow-setup)
  (meow-global-mode 1)

  )



;; (use-package general
;;   :demand t
;;   :config
;;   (general-create-definer leader-def
;;     :keymaps '(meow-normal-state-keymap meow-motion-state-keymap)
;;     :prefix "SPC")
;;   (leader-def
;;     "" nil
;;     ;; Top-levels
;;     ","   '(consult-buffer :wh "Switch buffer")
;;     "."   '(find-file :wh "Find file")
;;     "d"   '(make-directory :wh "Create directory")
;;     "r"   '(consult-recent-file :wh "Recent file")
;;     ;; b - buffers
;;     "b"   '(:ignore t :wh "buffers")
;;     "bi"  '(ibuffer :wh "ibuffer")
;;     "bk"  '(kill-current-buffer :wh "Kill buffer")
;;     "br"  '(kill-buffer :wh "Kill buffer")
;;     "bs"  '(save-buffer :wh "Save file")
;;     "bt"  '(revert-buffer-quick :wh "Revert buffer quick")
;;     ;; c - code / LSP
;;     "c"   '(:ignore t :wh "code")
;;     "ca"  '(eglot-code-actions :wh "Code actions")
;;     "cb"  '(xref-go-back :wh "Jump back")
;;     "cd"  '(xref-find-definitions :wh "Find definition")
;;     "cD"  '(xref-find-references :wh "Find references")
;;     "cf"  '(eglot-format :wh "Format buffer")
;;     "ci"  '(eglot-code-action-organize-imports :wh "Organize imports")
;;     "ck"  '(eldoc-doc-buffer :wh "Documentation buffer")
;;     "cm"  '(eglot-find-implementation :wh "Find implementation")
;;     "cr"  '(eglot-rename :wh "Rename symbol")
;;     "cs"  '(eglot-shutdown :wh "Shutdown eglot")
;;     "cS"  '(eglot :wh "Start eglot")
;;     "ct"  '(eglot-find-type-definition :wh "Find type definition")
;;     "cw"  '(consult-eglot-symbols :wh "Workspace symbols")
;;     ;; e - eval
;;     "e"   '(:ignore t :wh "eval")
;;     "eb"  '(eval-buffer :wh "Eval buffer")
;;     "ed"  '(eval-defun :wh "Eval defun")
;;     "ei"  '(ielm :wh "ielm")
;;     "el"  '(eval-last-sexp :wh "Eval sexp")
;;     "er"  '(eval-region :wh "Eval region")
;;     ;; f - diagnostics (Flymake, fed by Eglot/clangd)
;;     "f"   '(:ignore t :wh "errors/diagnostics")
;;     "fn"  '(flymake-goto-next-error :wh "Next diagnostic")
;;     "fp"  '(flymake-goto-prev-error :wh "Prev diagnostic")
;;     "fs"  '(flymake-show-buffer-diagnostics :wh "List diagnostics")
;;     ;; g - git
;;     "g"   '(:ignore t :wh "git")
;;     "gb"  '(magit-blame :wh "Git blame")
;;     "gl"  '(magit-log-current :wh "Git log")
;;     "gs"  '(magit-status :wh "Git status")
;;     ;; l - loading
;;     "l"   '(:ignore t :wh "loading")
;;     "lf"  '(my/load-file-or-init :wh "Custom load file")
;;     "ll"  '(load-file :wh "Load File")
;;     "li"  '(avy-goto-char-timer :wh "avy-goto-char-timer")
;;     ;; m - make / compile / debug
;;     "m"   '(:ignore t :wh "make/compile")
;;     "mc"  '(compile :wh "Compile")
;;     "md"  '(gdb :wh "Debug (GDB)")
;;     "mn"  '(next-error :wh "Next error")
;;     "mp"  '(previous-error :wh "Prev error")
;;     "mr"  '(recompile :wh "Recompile")
;;     ;; M - manuals / documentation
;;     "M"   '(:ignore t :wh "manuals")
;;     "Mc"  '(consult-info :wh "consult-info")
;;     "Mm"  '(man :wh "man")
;;     "Mr"  '(rfc-mode-browse :wh "RFC browse")
;;     "MR"  '(rfc-mode-read :wh "RFC by number")
;;     "Mw"  '(woman :wh "woman")
;;     ;; o - org (fills the prefix this block used to reserve)
;;     "o"   '(:ignore t :wh "org")
;;     "oa"  '(org-agenda :wh "Agenda")
;;     "ob"  '(org-switchb :wh "Switch org buffer")
;;     "oc"  '(org-capture :wh "Capture")
;;     "ol"  '(org-store-link :wh "Store link")
;;     ;; p - project (built-in project.el)
;;     "p"   '(:ignore t :wh "project")
;;     "pf"  '(project-find-file :wh "Find file in project")
;;     "pF"  '(project-root-find-file :wh "Project root find file")
;;     "pr"  '(project-find-regexp :wh "Grep in project")
;;     "pk"  '(project-kill-buffers :wh "Kill project buffers")
;;     "pp"  '(project-switch-project :wh "Switch project")
;;     "pd"  '(project-dired :wh "Dired project")
;;     "ps"  '(project-shell :wh "Shell project")
;;     "pS"  '(project-async-shell-command :wh "Async command")
;;     "pc"  '(project-recompile :wh "Project recompile")
;;     ;; s - scripts
;;     "s"   '(:ignore t :wh "scripts")
;;     "sr"  '(reference-func :wh "references")
;;     "sc"  '(compile-stale-files :wh "Compile stale config")
;;     ;; t - toggle
;;     "t"   '(:ignore t :wh "toggle")
;;     "tn"  '(display-line-numbers-mode :wh "Line numbers")
;;     "tt"  '(ghostel :wh "Terminal")
;;     "tv"  '(vterm :wh "vterm (fallback)")
;;     "tw"  '(whitespace-mode :wh "Whitespace")
;;     ;; w - windows
;;     "w"   '(:ignore t :wh "windows")
;;     "wb"  '(split-window-below :wh "Split horizontal")
;;     "wd"  '(delete-window :wh "Delete window")
;;     "wo" '(delete-other-windows :wh "Delete other windows")
;;     "wr"  '(split-window-right :wh "Split vertical")
;;     "ws"  '(other-window :wh "Other window")
;;     "wt"  '(switch-to-buffer-other-window :wh "Open and switch buffer")
;;     "wv" '(delete-other-windows-vertically :wh "Delete vertical windows")
;;     ;; Arrows swap this window's buffer with the neighbour's, sizes stay put,
;;     ;; and point follows the buffer.  Press the opposite arrow to put it back.
;;     "w <left>"  '(windmove-swap-states-left  :wh "Swap with left")
;;     "w <right>" '(windmove-swap-states-right :wh "Swap with right")
;;     "w <up>"    '(windmove-swap-states-up    :wh "Swap with above")
;;     "w <down>"  '(windmove-swap-states-down  :wh "Swap with below")
;;     "k"   '(:ignore t :wh "kmacro")
;;     "kk"  '(kmacro-end-or-call-macro-repeat :wh "Run macro (repeat with k)")
;;     "kn"  '(kmacro-name-last-macro :wh "Name last macro")
;;     "kb"  '(kmacro-bind-to-key :wh "Bind macro to key")
;;     "ki"  '(insert-kbd-macro :wh "Insert macro as elisp")
;;     "ke"  '(kmacro-edit-macro :wh "Edit macro")
;;     "ks"  '(kmacro-step-edit-macro :wh "Step-edit macro")
;;     "kl"  '(kmacro-edit-lossage :wh "Last 300 keys as macro")
;;     "kv"  '(kmacro-view-macro-repeat :wh "View macro")
;;     "km"  '(kmacro-menu :wh "Macro ring (menu)")
;;     "kr"  '(apply-macro-to-region-lines :wh "Apply to region lines (raw)")
;;     "kx"  '(kmacro-to-register :wh "Macro to register")
;;     "kq"  '(kbd-macro-query :wh "Query during macro")
;;     ;; counter
;;     "kc"  '(kmacro-set-counter :wh "Set counter")
;;     "ka"  '(kmacro-add-counter :wh "Add to counter")
;;     "kf"  '(kmacro-set-format :wh "Counter format")
;;     "kt"  '(kmacro-insert-counter :wh "Insert counter")
;;     ;; ring lol
;;     "kN"  '(kmacro-cycle-ring-next :wh "Ring next")
;;     "kP"  '(kmacro-cycle-ring-previous :wh "Ring previous")
;;     "kT"  '(kmacro-swap-ring :wh "Swap ring head")
;;     "kD"  '(kmacro-delete-ring-head :wh "Delete ring head")
;;     "q"   '(:ignore t :wh "quit")
;;     "qc"  '(save-buffers-kill-terminal :wh "Kill client")
;;     "qd"  '(save-buffers-kill-emacs :wh "Kill daemon")
;;     ))

(defun my/surround-region (beg end char)
  "用 CHAR 对应的一对符号包裹选区 BEG..END。"
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end)
             (read-char "Surround with: "))
     (user-error "请先选中内容")))
  (let* ((pairs '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}) (?< . ?>)))
         (pair (or (assq char pairs)    ; 输入左符号
                   (rassq char pairs)   ; 输入右符号
                   (cons char char))))  ; 引号、*、= 等两边相同
    (save-excursion
      ;; 先插尾部，beg 的位置不受影响
      (goto-char end)
      (insert (cdr pair))
      (goto-char beg)
      (insert (car pair)))
    (deactivate-mark)))


(use-package general
  :demand t
  :config
  
  ;; 自定义的meow按键
  (general-define-key
    :keymaps 'meow-normal-state-keymap
    "g"  '(:ignore t :wh "goto")
    "gg" '(beginning-of-buffer :wh "Beginning of buffer")
    "gf" '(dired-jump :wh "Dired")
    "gt" '(dired-jump :wh "Dired")
    "G"  '(end-of-buffer :wh "End of buffer")
    "C-z" '(my/meow-toggle-normal-motion)
    "@" '(meow-grab :wh "grab")
    "S"   '(my/surround-region :wh "Surround")
    "F"   '(flash-jump)
    "%" '(evil-matchit)
    "m" '(repeat :wh "")
    "<escape>" '(meow-cancel-selection :wh "Cancel selection")
    
    ) 
  
  (general-create-definer my/leader
    :keymaps '(meow-normal-state-keymap meow-motion-state-keymap)
    :prefix "SPC")
  (my/leader
    "" nil
    ;; ── 顶层 ──────────────────────────────
    ;; "SPC" '(project-find-file        :wh "find file (root)")
    ","       '(consult-buffer :wh "Switch buffer")
    "/"       '(consult-ripgrep :wh "Grep (root)")
    ":"       '(consult-complex-command :wh "Command history")
    "e"       '(project-dired :wh "Explorer (root)")
    "E"       '(dired-jump :wh "Explorer (cwd)")
    "-"       '(evil-window-split :wh "Split below")
    "|"       '(evil-window-vsplit :wh "Split right")
    "."       '(other-window :wh "Other window")
    "u"       '(universal-argument :wh "Universal-argument")

    "SPC"     '(execute-extended-command :wh "M-x")
    ;; ";" '(execute-extended-command :wh "M-x")

    "x"       '(org-capture :wh "Org-capture")
    "RET"     '(bookmark-jump :wh "Bookmark")
    "a"       '(org-agenda :wh "Agenda")

    ;; ── b: buffer ─────────────────────────
    "b"       '(:ignore t :wh "buffer")
    "bb"      '(mode-line-other-buffer :wh "Other buffer")
    "bd"      '(kill-current-buffer :wh "Delete")
    "bD"      '(kill-buffer-and-window :wh "Delete + window")
    "bo"      '(my/kill-other-buffers :wh "Delete others")

    "bs"      '(save-buffer :wh "Save-buffer")
    "bi"      '(ibuffer :wh "Ibuffer")
    "be"      '(eval-buffer :wh "Eval-buffer")
    ;; #todo narrow

    ;; ── c: code（eglot）───────────────────
    "c"       '(:ignore t :wh "code")
    "ca"      '(eglot-code-actions :wh "Code action")
    "cr"      '(eglot-rename :wh "Rename")
    "cf"      '(eglot-format :wh "Format")
    "cs"      '(consult-imenu :wh "Symbols")
    "cc"      '(compile :wh "Compile")
    "cC"      '(recompile :wh "Recompile")

    ;; ── f: file / find ────────────────────
    "f"       '(:ignore t :wh "file/find")
    "ff"      '(project-find-file :wh "Find (root)")
    "fF"      '(find-file :wh "Find (cwd)")
    "fr"      '(consult-recent-file :wh "Recent")
    "fb"      '(consult-buffer :wh "Buffers")
    "fc"      '(my/open-init :wh "Config file")
    "fe"      '(project-dired :wh "Explorer (root)")
    "fE"      '(dired-jump :wh "Explorer (cwd)")
    "ft"      '(ghostel :wh "Terminal")

    "fs"      '(save-buffer :wh "C-x C-s")

    ;; ── g: git（magit 替代 lazygit）───────
    "g"       '(:ignore t :wh "git")
    "gg"      '(magit-status :wh "Status")
    "gs"      '(magit-status :wh "Status")
    "gb"      '(magit-blame-addition :wh "Blame")
    "gl"      '(magit-log-current :wh "Log")
    "gL"      '(magit-log-buffer-file :wh "Log (file)")
    "gd"      '(magit-diff-buffer-file :wh "Diff (file)")

    ;; ── s: search（consult 替代 telescope）─
    "s"       '(:ignore t :wh "search")
    "sg"      '(consult-ripgrep :wh "Grep (root)")
    "sG"      '(my/grep-cwd :wh "Grep (cwd)")
    "sw"      '(my/search-word :wh "Word (root)")
    "sb"      '(consult-line :wh "Buffer lines")
    "sh"      '(describe-symbol :wh "Help")
    "sk"      '(embark-bindings :wh "Keymaps")
    "sm"      '(consult-mark :wh "Marks")
    "sj"      '(evil-show-jumps :wh "Jumplist")
    "sr"      '(query-replace-regexp :wh "Replace")
    "ss"      '(consult-imenu :wh "Symbols")
    "sS"      '(consult-imenu-multi :wh "Symbols (project)")
    "sd"      '(consult-flymake :wh "Diagnostics")
    "sc"      '(consult-complex-command :wh "Command history")
    "sC"      '(execute-extended-command :wh "Commands")
    "s\""     '(consult-register :wh "Registers")
    "sq"      '(consult-compile-error :wh "Quickfix")
    "sy"      '(consult-yank-from-kill-ring :wh "Kill ring")
    "sM"      '(consult-man :wh "Man pages")


    ;; ── w: windows ────────────────────────
    "w"       '(:ignore t :wh "windows")
    "ww"      '(other-window :wh "Other")
    "wd"      '(delete-window :wh "Delete")
    "w-"      '(evil-window-split :wh "Split below")
    "ws"      '(evil-window-split :wh "Split below")
    "w|"      '(evil-window-vsplit :wh "Split right")
    "wv"      '(evil-window-vsplit :wh "Split right")
    "wm"      '(my/toggle-maximize-window :wh "Maximize")

    "wb"      '(evil-window-left :wh "Left")
    "wn"      '(evil-window-down :wh "Down")
    "wp"      '(evil-window-up :wh "Up")
    "wf"      '(evil-window-right :wh "Right")

    "wj"      '(evil-window-split :wh "Split below")
    "wl"      '(evil-window-vsplit :wh "Split right")
    ;; 参考 doom 的窗口键位
    ;; #todo 使用 C-x 4


    ;; ── <tab>: tabs（tab-bar）────────────
    "t"       '(:ignore t :wh "tab")
    "t t"     '(tab-new :wh "New tab")
    "t d"     '(tab-close :wh "Close tab")
    "t j"     '(tab-next :wh "Next tab")
    "t k"     '(tab-previous :wh "Prev tab")
    "t o"     '(tab-close-other :wh "Close others")

    ;; ── q: quit ───────────────────────────
    "q"       '(:ignore t :wh "quit")
    "qq"      '(save-buffers-kill-terminal :wh "Quit Emacs")
    "qr"      '(restart-emacs :wh "Restart Emacs")
    ;; TODO copy/delete/rename/move file,copy file route.

    ;; ── h: help（LazyVim 没有，Emacs 特有）─
    "h"       '(:ignore t :wh "help")
    "hf"      '(describe-function :wh "Function")
    "hv"      '(describe-variable :wh "Variable")
    "hk"      '(describe-key :wh "Key")
    "hm"      '(describe-mode :wh "Mode")
    "hc"      '(describe-key-briefly :wh "Mode")
    "hi"      '(info :wh "Info")


    ;; -- n: Note: org mode journal and roam
    "n"       '(:ignore t :wh "journal&roam")
    "nj"      '(org-journal-new-entry :wh "New j entry")
    "no"      '(org-journal-open-current-journal-file :wh "Open journal")

    "nf"      '(org-roam-node-find :wh "Roam find node")
    "ni"      '(org-roam-node-insert :wh "Roam insert node")
    "nb"      '(org-roam-buffer-toggle :wh "Roam backlinks")
    "nt"      '(org-set-tags-command :wh "Org tag")
    "nT"      '(org-roam-tag-add :wh "Roam tag")
    "na"      '(org-roam-alias-add :wh "Roam alias")

    "ns"      '(org-roam-db-sync :wh "Roam sync")

    ;; -- r: register&bookmark
    "r"       '(:ignore t :wh "bookmark")
    "rr"      '(consult-bookmark :wh "Jump")
    "ra"      '(bookmark-set :wh "Add")
    "rd"      '(bookmark-delete :wh "Delete")
    "rn"      '(bookmark-rename :wh "Rename")
    "rl"      '(bookmark-bmenu-list :wh "List")


    ;; ;; ---- i: insert
    ;; "i"   '(:ignore t :which-key "insert")
    ;; "is"  '(consult-yasnippet          :which-key "yasnippet")
    ;; "iy"  '(consult-yank-replace          :which-key "yank-replace")

    ;; #TODO org mode text object
    ;; #TODO 把org emphasis 改造成类似 word 的感觉
    ))


;; 处理 rime 和 meow 的兼容性
(defvar-local my/meow-rime-was-active nil
  "离开 insert 状态时，当前 buffer 是否开着 rime。")

(defun my/meow-rime-off ()
  "离开 insert 状态：记录 rime 状态并关闭它。"
  (setq my/meow-rime-was-active
        (equal current-input-method "rime"))
  (when my/meow-rime-was-active
    (deactivate-input-method)))

(defun my/meow-rime-on ()
  "进入 insert 状态：如果之前开着 rime，就恢复它。"
  (when my/meow-rime-was-active
    (activate-input-method "rime")))

(add-hook 'meow-insert-exit-hook #'my/meow-rime-off)
(add-hook 'meow-insert-enter-hook #'my/meow-rime-on) 


(provide 'my-meow)

;;; my-meow.el ends here
