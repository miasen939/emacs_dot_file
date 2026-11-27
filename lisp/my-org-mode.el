;;; my-org-mode.el --- org-mode config -*- no-byte-compile: t; lexical-binding: t; -*-
;;; Commentary:
;; 需要依赖
;; md需要安装 pandoc

;; 配色： =M-x list-colors-display= =M-x color-name-to-rgb=
;; 
;; org - babel
;; org-bibtex
;; 
;; org attach 有点意思
;; 
;; 美化：org-modern org-super-agenda
;; 
;; 因为图片大时很卡，
;; 使用 =#+STARTUP: noinlineimage=
;; 显示图片 可以用 =C-c C-x C-v=  手动打开
;; 
;; 
;;; Code:
(use-package org
  :ensure nil
  :mode ("\\.org\\'" . org-mode)
  :bind (("C-c l" . org-store-link)
         ("C-c a" . org-agenda)
         )
  :hook (;;(org-mode . org-indent-mode)
         (org-mode . visual-line-mode)
         ;;(org-mode . org-link-preview-refresh)
         )
  :custom

  (org-return-follows-link t)
  (org-hide-emphasis-markers t)


  :config

        ;;; latex
  
  (add-hook 'LaTeX-mode-hook 'preview-auto-mode)

  ;; 常用快捷键
  ;; C-c C-p C-p  预览当前环境
  ;; C-c C-p C-r  预览选中区域
  ;; C-c C-p C-b  预览整个 buffer
  ;; C-c C-p C-c  清除预览
  (setq font-latex-fontify-script t)        ;; 上下标高亮
  (setq font-latex-fontify-sectioning 'color) ;; 章节标题彩色显示
  (setq org-format-latex-options
        (plist-put org-format-latex-options :scale 2.0))
  
        ;;; latex ends
  
  (setq org-archive-location "./archive.org::") ;archive
  ;; (setq org-ellipsis " ⤵")
  ;; (setq org-ellipsis " ▾")
  (setq org-ellipsis "...")
 
  ;; (setq org-startup-with-inline-images t)

  ;; phone refile

  (setq org-refile-targets
        '((nil :maxlevel . 1)
          (org-agenda-files :maxlevel . 1)))

  (setq org-refile-use-outline-path 'file)        ; 显示文件名前缀
  (setq org-outline-path-complete-in-steps nil)   ; 关键！一次性显示所有候选


  (setq image-use-external-converter t)
  (setq org-image-actual-width nil   ;; 使用图片原始宽度，不强制缩放
        image-transform-smoothing nil
        max-image-size nil)
  ;;(add-to-list 'org-modules 'org-habit)
  (setq org-modules '(org-habit
                      org-id      ;; 如果用 org-roam 或跨文件链接
                      org-attach  ;; 如果用附件
                      ))
  (org-load-modules-maybe t)  ;; org-habit 此时才真正加载完毕

  (setq org-habit-graph-column 50
        org-habit-preceding-days 30
        org-habit-following-days 3
        org-habit-show-habits-only-for-today t
        org-habit-show-all-today t)

  (with-eval-after-load 'ox
    (require 'ox-md))

  ;; img

  ;;org-todo
  (setq org-todo-keywords
        '((sequence "TODO(t!)" "NEXT(n!)" "SOMEDAY(s!)" "PLANNING(p!)" "IN-PROGRESS(i@/!)" "QUESTION(q!)"
                    "BLOCKED(b@/!)" "WAITING(w@/!)" "|" "DONE(d!)" "QUIT(Q@/!)" "CANCELED(c@/!)")))
  ;;(setq org-log-done 'note)
  ;;(setq org-log-done 'time)
  
  (setq org-log-into-drawer t)
  ;; TODO colors
  (setq org-todo-keyword-faces
        '(
          ("TODO" . (:foreground "GoldenRod" :weight bold))
          ("NEXT" . (:foreground "DeepSkyBlue1" :weight bold)) ;蓝色
          ("QUESTION" . (:foreground "CYAN" :weight bold)) ;蓝色
          ("SOMEDAY" . (:foreground "RosyBrown" :weight bold))
          ("PLANNING" . (:foreground "DeepPink" :weight bold))
          ("IN-PROGRESS" . (:foreground "Cyan" :weight bold))
          ("BLOCKED" . (:foreground "Red" :weight bold))
          ("WAITING" . (:foreground "khaki4" :weight bold)) ;
          ("DONE" . (:foreground "LimeGreen" :weight bold))
          ("CANCELED" . (:foreground "DimGrey" :weight bold))
          ("QUIT" . (:foreground "DimGrey" :weight bold))
          ))
  ;;org-agenda
  (setq org-agenda-files 
        '("~/Documents/roam-note/daily/org-agenda/TODOs.org"
          "~/Documents/roam-note/daily/org-agenda/habits.org")
        ) ;;一定要注意，改这个路径的同时要改org capture的路径


  ;; org mode 画图
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((dot . t)))
  
  (with-eval-after-load 'org
    (set-face-attribute 'org-document-title nil :height 1.8 :weight 'bold :family "Noto Serif CJK SC")
    (set-face-attribute 'org-level-1 nil :height 1.4 :weight 'bold :family "Noto Sans CJK SC")
    (set-face-attribute 'org-level-2 nil :height 1.25 :weight 'bold :family "Noto Sans CJK SC")
    (set-face-attribute 'org-level-3 nil :height 1.15 :weight 'semi-bold :family "Noto Sans CJK SC")
    (set-face-attribute 'org-level-4 nil :height 1.05 :family "Noto Sans CJK SC")
    (set-face-attribute 'org-level-5 nil :height 1.0)
    (set-face-attribute 'org-level-6 nil :height 1.0))


  ;; org-mode conifg ends here
  )


(defun my/org-capture-link-to-current-heading ()
  "在 capture 模板里调用，返回触发 capture 时所在 heading 的链接."
  (if (and my/org-capture-source-file
           my/org-capture-source-heading)
      (org-link-make-string
       (concat "id:" my/org-capture-source-id)
       my/org-capture-source-heading)
    ""))

(defvar my/org-capture-source-file nil)
(defvar my/org-capture-source-heading nil)
(defvar my/org-capture-source-id nil)

(defun my/org-capture-save-context ()
  "在 capture 打开前记录当前 buffer 的 heading 信息."
  (when (derived-mode-p 'org-mode)
    (setq my/org-capture-source-file    (buffer-file-name)
          my/org-capture-source-heading (org-get-heading t t t t)
          my/org-capture-source-id      (org-id-get (point)))))

(add-hook 'org-capture-before-finalize-hook
          (lambda () (setq my/org-capture-source-file    nil
                           my/org-capture-source-heading nil
                           my/org-capture-source-id      nil)))

;; 关键：在 org-capture 被调用前先保存上下文
(advice-add 'org-capture :before
            (lambda (&rest _) (my/org-capture-save-context)))

(use-package org-capture
  :ensure nil
  :bind ("C-c c" . org-capture)
  :config

  (defun my/org-capture-goto-eof ()
    "跳到当前文件末尾。"
    (goto-char (point-max)))

(defun my/org-capture-goto-current-heading ()
  "定位到当前 heading。"
  (org-back-to-heading t))

(setq org-capture-templates
      '(   ;; ("r" "roam-todo (链接到当前 heading)" entry
        ;;  (file+headline "~//org-agenda/TODOs.org" "roam-todo")
        ;;  "* TODO %?\n  来源: %(my/org-capture-link-to-current-heading)\n  %U\n"
        ;;  :empty-lines 1)
        
        ;; ("s" "SOMEDAY" entry
        ;;  (file+headline "~/Documents/roam-note/daily/org-agenda/TODOs.org" "inbox:inbox:")
        ;;  "* SOMEDAY %?\n  %U\n")
        ;; ("i" "灵感想法idea" entry
        ;;  (file+headline "~/Documents/roam-note/daily/org-agenda/TODOs.org" "IDEA")
        ;;  "* SOMEDAY %?\nSCHEDULED: %(format-time-string \"<%Y-%m-%d %a>\" (time-add (current-time) (days-to-time 30)))  %U\n") ;三十天后再审视之前的想法
        ("t" "Todo" entry
         (file+headline "~/Documents/roam-note/daily/org-agenda/TODOs.org" "inbox:inbox:")
         "* TODO %?\nSCHEDULED: %T\n")

        ("e" "new heading end of file" entry
         (function my/org-capture-goto-eof)
         "* %?\n%U")

        ("s" "new subtree" entry
         (function my/org-capture-goto-current-heading)
         "* %?\n%U")
;; ("i" "inbox" entry
;;  
;;  "* %?\n:PROPERTIES:\n:ID:       %(org-id-new)\n::END:\n%U\n")

           )))



(use-package org-appear
  :hook (org-mode . org-appear-mode)
  :config
  (setq org-appear-autoemphasis t   ;; *bold* / /italic/
        org-appear-autolinks t      ;; 链接
        org-appear-autosubmarkers t
        org-appear-autokeywords t
        )
  )

;; (use-package org-auto-tangle
;;   :hook (org-mode . org-auto-tangle-mode))

;; (use-package org-transclusion
;;   :after org
;;   :bind (("S-<f12>" . org-transclusion-add)
;;          ("C-.  m" . org-transclusion-transient-menu)
;;          ("C-.  t" . org-transclusion-mode)
;;          ))

;; (use-package org-bullets
;;   :ensure t
;;   :hook (org-mode . org-bullets-mode)
;;   :custom
;;   (org-bullets-bullet-list '("◉" "○" "✿" "✸" "◆" "▶")))

;; (use-package org-superstar
;;   :ensure t
;;   :hook (org-mode . org-superstar-mode)
;;   :custom
;;   ;; 标题符号（对应 1–8 级）
;;   (org-superstar-headline-bullets-list '("◉" "✿" "○" "✸" "◆" "◇" "▶" "▷"))
;; 
;;   ;; 列表符号
;;   (org-superstar-item-bullet-alist '((?- . ?•)
;;                                      (?+ . ?➤)
;;                                      (?* . ?◦)
;;                                      ))
;; 
;;   ;; checkbox 没美化
;;   
;; 
;;   ;; 隐藏前导星号，只显示最后一级的符号
;;   (org-hide-leading-stars t)
;; 
;;   ;; 让普通列表的 * 不被当作标题处理
;;   (org-superstar-prettify-item-bullets t)
;; 
;;   
;;   )



(setq org-list-demote-modify-bullet
      '(("-" . "+")     ; 第一级是 - ，降级/嵌套后变成 +
        ("+" . "*")     ; 第二级 + 变成 *
        ("*" . "-")     ; 第三级 * 再变回 - （循环）
        ))

(use-package org-modern
  :hook (org-mode . org-modern-mode)
  :custom
  ;; (org-modern-block t)
  (org-modern-table nil)                
  (org-modern-timestamp nil)
  (org-modern-tag nil)
  (org-modern-priority nil)
  ;; (org-modern-star t)
  (org-modern-checkbox nil)
  (org-modern-todo nil)
  ;; (org-modern-list nil)
  )



(use-package org-ql
  :bind()
  :config
  (setq org-ql-views
        (list

         ;; 今日待办
         (cons "今日待办"
               (list :buffers-files org-agenda-files
                     :query '(and (todo "TODO" "NEXT")
                                  (scheduled :on today))
                     :sort '(priority date)
                     :super-groups '((:auto-priority t))
                     :title "今日待办"))

         ;; 本周任务
         (cons "本周任务"
               (list :buffers-files org-agenda-files
                     :query '(and (todo "TODO" "NEXT" "WAITING")
                                  (scheduled :from today :to +7))
                     :sort '(date priority)
                     :title "本周任务"))

         ;; 所有 NEXT 行动
         (cons "下一步行动 (NEXT)"
               (list :buffers-files org-agenda-files
                     :query '(todo "NEXT")
                     :sort '(priority date)
                     :super-groups '((:auto-tags t))
                     :title "下一步行动"))

         ;; 已过期任务
         (cons "已逾期"
               (list :buffers-files org-agenda-files
                     :query '(and (todo "TODO" "NEXT" "WAITING")
                                  (deadline :to -1))
                     :sort '(date priority)
                     :title "已逾期任务"))

         ;; 等待中
         (cons "等待中 (WAITING)"
               (list :buffers-files org-agenda-files
                     :query '(todo "WAITING")
                     :sort '(date)
                     :title "等待中"))

         ;; 近30天归档/完成
         (cons "近期已完成"
               (list :buffers-files org-agenda-files
                     :query '(and (todo "DONE" "CANCELLED")
                                  (closed :from -30 :to today))
                     :sort '(date)
                     :title "近期已完成（30天内）"))

         ;; 高优先级
         (cons "高优先级"
               (list :buffers-files org-agenda-files
                     :query '(and (todo "TODO" "NEXT")
                                  (priority >= "B"))
                     :sort '(priority date)
                     :title "高优先级任务"))

         ;; 卡片/笔记检索（标签为 :note:）
         (cons "所有笔记"
               (list :buffers-files org-agenda-files
                     :query '(tags "note")
                     :sort '(date)
                     :title "笔记"))))
  )

(global-set-key (kbd "C-c q v") #'org-ql-view)          ;; 打开视图选择
(global-set-key (kbd "C-c q s") #'org-ql-search)         ;; 即时搜索
(global-set-key (kbd "C-c q f") #'org-ql-find)           ;; 模糊查找 heading



;; ============================================================
;; org-ql-search 的常用查询示例（可直接在 M-x org-ql-search 输入）
;; ============================================================

;; 以下为注释示例，不需要执行，供参考：

;; 查找包含 "项目X" 的 TODO
;; (and (todo) (heading "项目X"))

;; 查找带有 :work: 标签且未完成的任务
;; (and (todo) (tags "work"))

;; 查找 deadline 在未来7天内的任务
;; (deadline :from today :to +7)

;; 查找 priority A 的所有条目
;; (priority "A")

;; 全文搜索含有某关键词的条目
;; (rifle "关键词")

(use-package org-agenda
  :ensure nil
  :config
  (defun my/org-skip-habit ()
    "跳过 habit 条目。"
    (when (org-is-habit-p)
      (or (outline-next-heading) (point-max))))

  (defun my/org-skip-non-habit ()
    "只保留 habit 条目。"
    (unless (org-is-habit-p)
      (or (outline-next-heading) (point-max))))

  (setq org-agenda-custom-commands
        '(("w" "我的周视图"
           ((agenda ""
                    ((org-agenda-span 'week)
                     (org-agenda-skip-function
                      '(or (my/org-skip-habit)
                           (org-agenda-skip-entry-if 'todo '("SOMEDAY" "IN-PROGRESS" "WAITING"))))))
            (agenda ""
                    ((org-agenda-span 'day)
                     (org-agenda-overriding-header "🔁 习惯")
                     (org-agenda-skip-function 'my/org-skip-non-habit)
                     (org-habit-show-all-today t)))
            (todo "IN-PROGRESS"
                  ((org-agenda-overriding-header "🔄 进行中")))
            (todo "WAITING"
                  ((org-agenda-overriding-header "⏳ 等待中")))))))

  ;; (setq org-agenda-custom-commands
  ;;     '(("w" "我的周视图"
  ;;        ((agenda "" ((org-agenda-span 'week)
  ;;                      (org-agenda-skip-function
  ;;                       '(org-agenda-skip-entry-if 'todo '("IN-PROGRESS" "WAITING")))))
  ;;         (todo "IN-PROGRESS"
  ;;               ((org-agenda-overriding-header "🔄 进行中")))
  ;;         (todo "WAITING"
  ;;               ((org-agenda-overriding-header "⏳ 等待中")))))
  ;;         )
  ;;       
  ;;     
  ;;     )
  )


(use-package org-super-agenda
  :ensure t
  :config
  (org-super-agenda-mode 1))

;;示例：在 org-agenda 中启用超级分组
(setq org-super-agenda-groups
      '((:name "今日"
               :time-grid t
               :scheduled today)
        (:name "逾期"
               :deadline past)
        (:name "高优先级"
               :priority "A")
        (:name "等待"
               :todo "WAITING")
        (:name "其他"
               :anything)))

;; 需要外部依赖
;; org-download 是在orgmode里方便插入图片的工具。
;; ubuntu需要下载 xclip
;; CachyOS需要 wl-clipboard
;; 
;; 我真的是无语了，drag and drop的行为我研究了好久没弄明白，明明一行配置没改，现在org-dwonload死活没法drag了
;; 在不同地方copy行为也不一样
;; 
;; 现在的凑合用法是 在 Gwenview里复制图片，然后用 org-download-clipboard 来粘贴

(use-package org-download
:after org
:bind (:map org-mode-map
            ("C-c C-M-y" . org-download-clipboard)   ; 推荐快捷键：粘贴剪贴板图片
            ("C-c M-y"   . org-download-yank))       ; 另一种常用快捷键
:config
;; 核心配置写在这里
;; (setq-default org-download-image-dir "~/Documents/roam-note/static/")
(setq-default org-download-image-dir "./static/")

;; (setq org-download-method 'directory
;;       org-download-image-dir "./static/")

(setq org-download-link-format "[[file:%s]]\n"
      org-download-link-format-function
      (lambda (link)
        (format "[[file:%s]]\n" (file-relative-name link))))

;; 是否自动给文件名加时间戳前缀（避免重名）
(setq org-download-timestamp "_%Y%m%d_%H%M%S")

;; Mac/Linux 剪贴板截图特别推荐再加这一行
;; (when (eq system-type 'darwin)   ; macOS
;;   (setq org-download-screenshot-method "screencapture -i %s"))
(setq org-image-actual-width '(600))
;;(setq org-download-heading-lvl nil)
 (advice-add 'org-download-clipboard :around
              (lambda (orig-fn &rest args)
                (cl-letf (((symbol-function 'org-id-get-create)
                           (lambda (&rest _) (org-id-get (point)))))
                  (apply orig-fn args))))

)

;; =org-id-get-create=
;; =org-roam-alias-add=
;; 
;; (org-roam-completion-everywhere
;; ("C-M-i"    . completion-at-point))
;; (setq org-roam-dailies-directory "~/Documents/roamnote/roamdaily/")

(use-package org-roam
  :custom
  (org-roam-directory (file-truename "~/Documents/roam-note/"))
  (org-roam-capture-templates
   '(    ("d" "default" plain "%?"
          :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n#+date: %U\n")
          :unnarrowed t)
         
    ;;      ("M" "MOC note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :MOC:
    ;;     ")
    ;;       :unnarrowed t)
    ;;      
    ;;      ("D" "directory note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :directory:
    ;; ")
    ;;       :unnarrowed t)
    ;;      
    ;;      ("f" "fleeting note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :fleeting:
    ;; ")
    ;;       :unnarrowed t)
    ;; 
    ;;      ("p" "princeple note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :princeple:
    ;; ")
    ;;       :unnarrowed t)
    ;; 
    ;;      ("m" "mechanism note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :mecanism:
    ;; ")
    ;;       :unnarrowed t)
         
         ("0" "person note" plain "%?"
          :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                             "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :person:
    ")
          :unnarrowed t)
         
         
    ;;      ("P" "project notes" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :project:\n\n
    ;; ")
    ;;       :unnarrowed t)
    ;;      ("t" "terminology" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :terminology:
    ;; ")
         ;;       :unnarrowed t)
         
         ;; ("R" "Reference (Academic)" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :reference:academic\n\n* source\n\n* notes\n
    ;; ")
    ;; 
    ;;       :unnarrowed t)
         
         
 ;;         ("R" "Reference (Academic)" plain
;;           "%?"
;;           :target (file+head
;;                    "${citar-citekey}.org"   ; citar-org-roam 会自动加上 subdir
;;                    "#+title: ${citar-title}\n\
;; #+date: %U\n\
;; #+filetags: :reference:academic:\n\n\
;; :PROPERTIES:\n\
;; :ROAM_REFS: [cite:@${citar-citekey}]\n\
;; :AUTHOR: ${citar-author}\n\
;; :YEAR: ${citar-date}\n\
;; :DOI: ${citar-doi}\n\
;; :JOURNAL: ${citar-journal}\n\
;; :TYPE: ${citar-type}\n\
;; :END:\n\n\
;; * Source\n\
;; - [cite:@${citar-citekey}]\n\
;; - DOI: [[https://doi.org/${citar-doi}][${citar-doi}]]\n\
;; - Journal: ${citar-journal}\n\n\
;; * Notes\n\n\
;; * Summary\n")
;;           :unnarrowed t
         ;;           :immediate-finish t)

    ;;      ("n" "literature note" plain
    ;;       "%?"
    ;;       :target
    ;;       (file+head
    ;;        "%(expand-file-name (or citar-org-roam-subdir \"\") org-roam-directory)/${citar-citekey}.org"
    ;;        "#+title: ${citar-citekey} (${citar-date}). ${note-title}.\n#+created: %U\n#+last_modified: %U\n\n")
    ;;       :unnarrowed t)
    ;;      
    ;;      ("r" "Reference (Informal) etc" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :informal reference:\n\n* source\n\n* notes\n
    ;; ")
    ;; 
    ;;       :unnarrowed t)
    ;;      ("o" "anime/manga/game/visual novel note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :otaku:\n\n* source
    ;; ")
    ;;       :unnarrowed t)
    ;;      ("T" "Thoughts note" plain "%?"
    ;;       :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
    ;;                          "#+title: ${title}\n\n#+date: %U\n\n#+filetags: :thoughts:
    ;; ")
    ;;       :unnarrowed t)
         )
   )

  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n p" . org-roam-buffer-display-dedicated)
         ("C-c n f" . org-roam-node-find)
         ("C-c n g" . org-id-get-create)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n c" . org-roam-capture)
         ("C-c n t" . org-roam-tag-add)
         ("C-c n a" . org-roam-alias-add)
         ("C-c n A" . org-roam-alias-remove)
         ;; Dailies
         ("C-c n j" . org-roam-dailies-capture-today)
         ("C-c n I" . org-roam-node-insert-immediate)
         ("C-c n 3" . org-roam-dailies-goto-next-note)
         ("C-c n 2" . org-roam-dailies-goto-previous-note)
         ("C-c n 1" . org-roam-dailies-goto-today)
         ("C-c n <left>" . org-roam-dailies-goto-previous-note)
         ("C-c n <right>" . org-roam-dailies-goto-next-note )
         ("C-c n e" . org-roam-dailies-goto-next-note )
         ("C-c n w" . org-roam-dailies-goto-today )
         ("C-c n q" . org-roam-dailies-goto-previous-note )
         )
  
  :bind-keymap
  ("C-c n d" . org-roam-dailies-map)
  :config

  (defun org-roam-node-insert-immediate (arg &rest args)
    (interactive "P")
    (let ((args (cons arg args))
          (org-roam-capture-templates (list (append (car org-roam-capture-templates)
                                                    '(:immediate-finish t)))))
      (apply #'org-roam-node-insert args)))    
  
  (setq org-id-locations-file "~/.emacs.d/var/.org-id-locations")
  ;; If you're using a vertical completion framework, you might want a more informative completion interface
  (setq org-roam-dailies-capture-templates
        '(("d" "default" entry "* %<%I:%M %p>: %?"
           :if-new (file+head "%<%Y-%m-%d>.org" "
#+title: %<%Y-%m-%d>\n
"))))
  
;; (setq org-id-link-to-org-use-id 'nil)
  ;; If using org-roam-protocol

(setq org-roam-node-display-template
      (concat "${title:*} " (propertize "${tags:20}" 'face 'org-tag)))

(org-roam-db-autosync-mode)


;; (defun my/org-roam-copy-todo-to-today ()
;;   (interactive)
;;   (let ((org-refile-keep t) ;; Set this to nil to delete the original!
;;         (org-roam-dailies-capture-templates
;;           '(("t" "tasks" entry "%?"
;;              :if-new (file+head+olp "%<%Y-%m-%d>.org" "#+title: %<%Y-%m-%d>\n" ("Tasks")))))
;;         (org-after-refile-insert-hook #'save-buffer)
;;         today-file
;;         pos)
;;     (save-window-excursion
;;       (org-roam-dailies--capture (current-time) t)
;;       (setq today-file (buffer-file-name))
;;       (setq pos (point)))
;; 
;;     ;; Only refile if the target file is different than the current file
;;     (unless (equal (file-truename today-file)
;;                    (file-truename (buffer-file-name)))
;;       (org-refile nil nil (list "Tasks" today-file nil pos)))))
;; 
;; (add-to-list 'org-after-todo-state-change-hook
;;              (lambda ()
;;                (when (equal org-state "DONE")
;;                  (my/org-roam-copy-todo-to-today))))


(require 'org-roam-protocol)
)

(use-package consult-org-roam
  :after org-roam
  :init
  (require 'consult-org-roam)
  (consult-org-roam-mode 1)
  
  :custom
  ;; Use `ripgrep' for searching with `consult-org-roam-search'
  (consult-org-roam-grep-func #'consult-ripgrep)
  ;; Configure a custom narrow key for `consult-buffer'
  (consult-org-roam-buffer-narrow-key ?r)
  ;; Display org-roam buffers right after non-org-roam buffers
  ;; in consult-buffer (and not down at the bottom)
  (consult-org-roam-buffer-after-buffers t) 
  :config
  (consult-customize
   consult-org-roam-forward-links
   :preview-key "M-.")
  
  (define-key global-map (kbd "C-c n b") #'consult-org-roam-backlinks)
  (define-key global-map (kbd "C-c n B") #'consult-org-roam-backlinks-recursive)
  (define-key global-map (kbd "C-c n ,") #'consult-org-roam-forward-links)
  :bind
  ("C-c n r" . consult-org-roam-search)
  ;; ("C-c n e" . consult-org-roam-file-find)
  )



;; (use-package org-roam-timestamps
;;   :after org-roam
;;   :init
;;   (require 'org-roam-timestamps)
;;   (org-roam-timestamps-mode 1)
;;   :config
;;   (setq org-roam-timestamps-remember-timestamps t)
;;   (setq org-roam-timestamps-minimum-gap 3600)
;;   )

(use-package org-roam-ui
  :config
  (setq org-roam-ui-sync-theme t
        org-roam-ui-follow t
        org-roam-ui-update-on-save t
        org-roam-ui-open-on-start nil)
  ;; (org-roam-ui-mode +1)  ; 手动启用或加 hook
  )

(use-package markdown-mode
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :bind (:map markdown-mode-map
              ("C-c C-c p" . markdown-preview)
              ("C-c C-c l" . markdown-live-preview-mode)
              ("C-c C-s c" . markdown-insert-code)
              ("C-c C-s C" . markdown-insert-gfm-code-block)
              ("C-c C-s b" . markdown-insert-bold)
              ("C-c C-s i" . markdown-insert-italic)
              ("C-c C-l" . markdown-insert-link)
              ("C-c C-i" . markdown-insert-image)
              ("C-c C-n" . markdown-next-heading)
              ("C-c C-p" . markdown-previous-heading))
  :custom
  (markdown-command "pandoc")
  (markdown-fontify-code-blocks-natively t)
  (markdown-enable-math t)
  (markdown-gfm-use-electric-backquote t)
  (markdown-asymmetric-header t))

(use-package markdown-toc
  :after markdown-mode
  :bind (:map markdown-mode-map
              ("C-c C-t" . markdown-toc-generate-or-refresh-toc))
  :custom
  (markdown-toc-header-toc-start "<!-- TOC -->")
  (markdown-toc-header-toc-end "<!-- /TOC -->"))

(use-package valign
  :after markdown-mode
  :hook ((org-mode markdown-mode) . valign-mode) 
 :custom
  (valign-fancy-bar t))


;; 依赖：kde + wayland + notify-send
;; =M-x org-pomodoro=  then =clock-out
;; =C-u org-clock-in=
;; 
;; notify-send 这个命令可以自定义图标和显示时长
;; ~notify-send -i appointment -t 8000 '🍅 番茄结束' '该休息了'~
(use-package org-pomodoro
  :after org
  :custom
  (org-pomodoro-length 45) ;;工作时长
  (org-pomodoro-short-break-length 7) ;;休息
  (org-pomodoro-long-break-length 26)
  (org-pomodoro-long-break-frequency 4)
  ;; 声音（macOS 自带，Linux 换成你系统有的 .wav）
  (org-pomodoro-ticking-sound nil)          ; 不要滴答声
  (org-pomodoro-finished-sound-p t)
  (org-pomodoro-short-break-sound-p t)
  (org-pomodoro-long-break-sound-p t)
  :bind
  (:map org-agenda-mode-map
        ("P" . org-pomodoro))               ; 覆盖原来的 clock-in
  :config

  
  ;; kde + wayland 桌面通知
  
  (add-hook 'org-pomodoro-finished-hook
            (lambda ()
              (shell-command "notify-send '🍅 番茄结束' '该休息了'")))
  (add-hook 'org-pomodoro-break-finished-hook
            (lambda ()
              (shell-command "notify-send '☕ 休息结束' '开始下一个番茄'")))
  (add-hook 'org-pomodoro-long-break-finished-hook
            (lambda ()
              (shell-command "notify-send '☕ 长休息结束' '开始下一个番茄'")))
  ;;自动确认
  ;; (add-hook 'org-pomodoro-break-finished-hook
  ;;           (lambda ()
  ;;             (org-pomodoro)))
  
  ;; 弹出式确认
  ;; (add-hook 'org-pomodoro-break-finished-hook
  ;;           (lambda ()
  ;;             (when (y-or-n-p "Break finished! Start another pomodoro?")
  ;;               (org-pomodoro))))
  )

;;;cite
;; (setq org-cite-global-bibliography '("~/references.bib"))
;; (setq org-cite-insert-processor 'citar)   ;; 可选，用 citar 来补全
;; (setq org-cite-follow-processor 'citar)
(use-package oc
  :ensure nil  
  :config
  (setq org-cite-global-bibliography '("~/Documents/references.bib/Exported Items.bib"))
  ;; 导出后端：csl 支持 APA/Chicago 等样式
  (setq org-cite-export-processors
        '((latex . (biblatex))         ;; 导出 PDF 用 biblatex
          (t     . (csl "apa.csl")))))  ;; 其他格式用 CSL/APA



(use-package citar
  :ensure t
  :after oc
  :custom
  ;; 指向同一个 .bib 文件
  (citar-bibliography '("~/Documents/references.bib/Exported Items.bib"))
  ;; PDF、笔记、链接的存放位置
  (citar-library-paths '("~/Zotero/storage/"))
  (citar-notes-paths   '("~/Documents/roam-note/"))

  ;; 让 org-cite 的插入/跟随/激活都走 citar
  (org-cite-insert-processor   'citar)
  (org-cite-follow-processor   'citar)
  (org-cite-activate-processor 'citar)

  :bind
  (("C-c b b" . citar-insert-citation)   ;; 插入引用
   ("C-c b o" . citar-open)              ;; 打开 PDF 或链接
   ("C-c b n" . citar-open-notes)        ;; 打开/创建笔记
   ("C-c b e" . citar-open-entry)        ;; 查看 BibTeX 条目
   ("C-c b r" . citar-refresh))          ;; 手动刷新 .bib

  :config
  ;; 在 org buffer 里用 C-c b i 也可以插入
  (with-eval-after-load 'org
    (define-key org-mode-map (kbd "C-c b i") #'org-cite-insert))
  )


(use-package citar-embark
  :ensure t
  :after (citar embark)
  :config
  (citar-embark-mode)
  )


;; (use-package citar-org-roam
;;   :ensure t
;;   :after (citar org-roam)
;;   :custom
;;   (citar-org-roam-capture-template-key "R")
;;   (citar-org-roam-subdir "academic_references")        ; 笔记统一放在这里
;;   (citar-org-roam-note-title-template "${author} (${date}) - ${title}")
;;   :config
;;   (citar-org-roam-mode)
;;   (setq citar-notes-source 'citar-org-roam)
;; 
;;   ;; 传递给模板的字段（必须用 . 分隔）
;;   (setq citar-org-roam-template-fields
;;         '((:citar-title  . "title")
;;           (:citar-author . "author")
;;           (:citar-date   . "date")
;;           (:citar-type   . "type")
;;           (:citar-citekey . "citekey")
;;           (:citar-doi    . "doi")
;;           (:citar-journal . "journal"))))

(use-package citar-org-roam
  :after (citar org-roam)
  :config
  (citar-org-roam-mode)
  (setq citar-org-roam-note-title-template "${author} - ${title}")
  (setq citar-org-roam-capture-template-key "n")
  (setq citar-org-roam-subdir "academic_references")
  )
;; org ref

(use-package auctex
  :defer t
  :ensure t
  )

(use-package tex
  :ensure nil
  :config
  ;; 自动解析文件
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)

  ;; 多文件文档支持
  (setq-default TeX-master nil)

  ;; 使用 PDF 模式
  (setq TeX-PDF-mode t)

  ;; 启用折叠模式
  (add-hook 'LaTeX-mode-hook 'TeX-fold-mode)

  ;; 启用数学模式预览
  (add-hook 'LaTeX-mode-hook 'LaTeX-math-mode)

  ;; 启用行号
  (add-hook 'LaTeX-mode-hook 'display-line-numbers-mode))






(use-package org-fragtog
  :hook (org-mode . org-fragtog-mode))  
(use-package cdlatex 
  :hook (org-mode . org-cdlatex-mode))

(use-package deft
  ;; :bind ("<f8>" . deft)
  :commands (deft)
  :config (setq deft-directory "~/Documents/roam-note/"
                deft-extensions '("md" "org")))


;; (use-package org-noter
;;   :ensure t
;;   :custom
;;   ;; 不要每次都新建 frame，在当前 frame 分割窗口
;;   (org-noter-always-create-frame t)
;;   ;; 笔记搜索路径（告诉 org-noter 去哪里找已有笔记）
;;   (org-noter-notes-search-path '("~/Documents/roam-note/org-noter"))
;;   ;; 笔记位置：写在文档对应的 heading 下
;;   (org-noter-separate-notes-from-heading t))

;; (use-package org-remark
;;   :config
;;   (org-remark-global-tracking-mode +1)
;; 
;;   ;; Optional if you would like to highlight websites via eww-mode
;;   (with-eval-after-load 'eww
;;     (org-remark-eww-mode +1))
;; 
;;   ;; Optional if you would like to highlight EPUB books via nov.el
;;   (with-eval-after-load 'nov
;;     (org-remark-nov-mode +1))
;; 
;;   ;; Optional if you would like to highlight Info documentation via Info-mode
;;   (with-eval-after-load 'info
;;     (org-remark-info-mode +1))
;;   )

(use-package olivetti)

;; repeat mode

;; Calfw：用月历查看 Org 日程
(use-package calfw
  :custom
  ;; 每周从星期一开始
  (calendar-week-start-day 1)

  ;; 长标题自动换行
  (calfw-render-line-breaker 'calfw-render-line-breaker-wordwrap)

  :config
  ;; 使用 Unicode 表格线
  (setq calfw-fchar-junction ?╬
        calfw-fchar-vertical-line ?║
        calfw-fchar-horizontal-line ?═
        calfw-fchar-left-junction ?╠
        calfw-fchar-right-junction ?╣
        calfw-fchar-top-junction ?╦
        calfw-fchar-top-left-corner ?╔
        calfw-fchar-top-right-corner ?╗)
  
    ;; 使用 ASCII 边框，避免中英文字体宽度造成错位
  ;; (setq calfw-fchar-junction ?+
  ;;       calfw-fchar-vertical-line ?|
  ;;       calfw-fchar-horizontal-line ?-
  ;;       calfw-fchar-left-junction ?+
  ;;       calfw-fchar-right-junction ?+
  ;;       calfw-fchar-top-junction ?+
  ;;       calfw-fchar-top-left-corner ?+
  ;;       calfw-fchar-top-right-corner ?+)
  )


(use-package calfw-org
  :ensure t
  :after (calfw org)
  :commands calfw-org-open-calendar
  :custom
  ;; 使用类似 Org Agenda 的按键
  (calfw-org-overwrite-default-keybinding t)
  )
(use-package org-timeblock
  :config
  (setq org-timeblock-span 3)
  )


;; (use-package org-gtd
;;   :ensure t
;;   :after org
;;   :demand t
;;   :init
;;   ;; Suppress upgrade warnings (must be set before package loads)
;;   (setq org-gtd-update-ack "4.0.0")
;;   ;; Where org-gtd will keep its files (defaults to ~/gtd/)
;;   (setq org-gtd-directory "~/Documents/roam-note/daily/org-agenda/gtd/")
;; 
;;   :custom
;;   ;; Configure TODO keyword states (options like "TODO(t)" or "DONE(d!)" are fine)
;;   (org-todo-keywords '((sequence "TODO" "NEXT" "WAIT" "|" "DONE" "CNCL")))
;; 
;;   ;; Map GTD semantic states to your keywords
;;   (org-gtd-keyword-mapping '((todo . "TODO")
;;                              (next . "NEXT")
;;                              (wait . "WAIT")
;;                              (canceled . "CNCL")))
;; 
;;   :config
;;   ;; REQUIRED: Enable org-edna for project dependencies
;;   (org-edna-mode 1)
;; 
;;   ;; Add org-gtd files to your agenda (must be in :config so org-gtd-directory is defined).
;;   ;; A directory entry is valid: org-mode scans every .org file inside it.
;;   ;; Already using org-agenda-files? Don't overwrite it - merge instead, e.g.:
;;   ;;   (add-to-list 'org-agenda-files org-gtd-directory)
;;   (setq org-agenda-files (list org-gtd-directory))
;; 
;;   :bind
;;   ;; Global keybindings (work anywhere in Emacs)
;;   (("C-c d c" . org-gtd-capture)
;;    ("C-c d e" . org-gtd-engage)
;;    ("C-c d p" . org-gtd-process-inbox)
;;    ("C-c d n" . org-gtd-show-all-next)
;;    ("C-c d s" . org-gtd-reflect-stuck-projects)
;; 
;;    ;; Keybinding for organizing items (only works in clarify buffers)
;;    :map org-gtd-clarify-mode-map
;;    ("C-c c" . org-gtd-organize)
;; 
;;    ;; Quick actions on tasks in agenda views (optional but recommended)
;;    :map org-agenda-mode-map
;;    ;; ("C-c ." . org-gtd-agenda-transient)
;;    ))

(use-package org-journal
  :ensure t
  :custom
  (org-journal-dir "~/Documents/roam-note/org-journal/")

  (org-journal-file-format "%Y.org")
  (org-journal-file-type 'yearly)

  (org-journal-date-type 'datetree)
  (org-journal-date-format "%Y-%m-%d %A ") ; 每日标题格式

  ;; (org-journal-carryover-items "TODO=\"TODO\"|TODO=\"NEXT\"|TODO=\"WAITING\"")
  (org-journal-carryover-items "")

  :bind
  ;; 常用快捷键映射
  (("C-c j j" . org-journal-new-entry)    ; 创建/打开今天的日记
   ("C-c j s" . org-journal-search)
   ("C-c j o" . org-journal-open-current-journal-file) ; 仅打开今日日记文件（不自动创建新节点/新时间戳）
   ("C-c j p" . org-journal-open-previous-entry) ; 打开上一篇日记条目
   ("C-c j n" . org-journal-open-next-entry)     ; 打开下一篇日记条目
   ("C-c j d" . org-journal-read-entry)          ; 弹窗选择指定日期并打开对应日记
   ("C-c j c" . calendar)
   )
  :config
  ;; 将 org-journal-dir 路径追加到已有的 org-agenda-files 列表中
  ;; add-to-list 会自动检查是否已存在，避免重复添加
  (add-to-list 'org-agenda-files org-journal-dir)
  (define-key org-journal-mode-map (kbd "C-c C-s") nil)
  ;; (define-key org-journal-mode-map (kbd "C-c C-f") nil)
  ;; (define-key org-journal-mode-map (kbd "C-c C-b") nil)
  (define-key org-journal-mode-map (kbd "C-c C-j") nil)
  )

;; (use-package org-timegrid
;;   :ensure (:host github :repo "Gleek/org-timegrid")
;;     )
  


;; (use-package org-timegrid
;;   :vc (:url "https://github.com/Gleek/org-timegrid")
;;   :init
;;   ;; The symbol `agenda' means: read events from `org-agenda-files'.
;;   (setq org-timegrid-org-files 'agenda
;;         org-timegrid-org-capture-file
;;         (expand-file-name "calendar.org" org-directory)
;;         org-timegrid-org-capture-template
;;         '(:target file
;;           :template "* %{title}\n%{time-range}\n%?")
;; 
;;         ;; Save Org buffers immediately after edits made in the calendar.
;;         org-timegrid-org-auto-save t
;; 
;;         ;; Set this to nil if repeating entries should be hidden.
;;         org-timegrid-org-show-repeaters t
;; 
;;         ;; The first matching tag supplies an event's colour.
;;         org-timegrid-org-tag-color-alist
;;         '(("work"     . indigo)
;;           ("personal" . green)
;;           ("reading"  . yellow)
;;           ("errand"   . cyan)))
;;   :config
;;   (require 'org-timegrid-org))

;; This is part of the same package. It adds a read-only day strip to Org
;; Agenda; pressing RET on the strip opens the editable week view.
;; (use-package org-timegrid-agenda
;;   :ensure nil
;;   :after org-agenda
;;   :init
;;   ;; nil inserts the strip at the top. To place it after a particular custom
;;   ;; agenda block, use a regexp matching that block's heading instead.
;;   (setq org-timegrid-agenda-insert-after nil
;;         org-timegrid-agenda-separator t
;;         org-timegrid-agenda-minutes-before 180
;;         org-timegrid-agenda-minutes-after 180)
;;   :config
;;   (org-timegrid-agenda-mode 1))



;; (setq org-tag-persistent-alist
;;       '((:startgrouptag)
;;         ("otaku")
;;         (:grouptags)
;;         ("Anime") ("Lnovel") ("VN") ("Game") ("Manga") ("Omusic")
;;         (:endgrouptag)
;; 
;;         (:startgrouptag)
;;         ("review")
;;         (:grouptags)
;;         ("article") ("video") ("book") ("movie") ("drama")
;;         (:endgrouptag)
;; 
;;         (:startgrouptag)
;;         ("people")
;;         (:grouptags)
;;         ("channel") ("person") ("figure")
;;         (:endgrouptag)
;; 
;;         (:startgrouptag)
;;         ("meta")
;;         (:grouptags)
;;         ("important")
;;         (:endgrouptag)
;; 
;;         (:startgrouptag)
;;         ("agenda")
;;         (:grouptags)
;;         ("_SOMEDAY") ("_WAITNG") ("_LONGTERM") ("_PARTIAL") ("_ABANDONED") ("_INFEASIBLE") ("_MOOT")
;;         (:endgrouptag)
;; 
;;         (:startgrouptag)
;;         ("reflection")
;;         (:grouptags)
;;         ("#reflection") ("#monthlyLookback") ("#yearlyLookback")
;;         (:endgrouptag)))

;; vulpea?

;; org draw


(use-package ox-hugo)

;; org bookmarks

;; (defvar my/bookmarks-file (expand-file-name "~/org/bookmarks.org"))
(defvar my/bookmarks-file (expand-file-name "~/Documents/roam-note/org-bookmarks.org"))

(use-package org-cliplink
  :ensure t
  :after org)

(with-eval-after-load 'org-capture
  ;; 浏览器扩展调用：扩展设置里把模板键改成 "b"
  (add-to-list 'org-capture-templates
               `("b" "Bookmark (browser)" entry
                 (file+headline ,my/bookmarks-file "Inbox")
                 "* [[%:link][%:description]]\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i%?"
                 :empty-lines 1))
  ;; Emacs 内调用：先在浏览器复制 URL
  (add-to-list 'org-capture-templates
               `("l" "Bookmark (clipboard)" entry
                 (file+headline ,my/bookmarks-file "Inbox")
                 "* %(org-cliplink-capture)\n:PROPERTIES:\n:CREATED: %U\n:END:\n%?"
                 :empty-lines 1)))

;; refile 目标：书签文件的前三层，即分类和其下的具体项目
;; (setq org-refile-targets `((,my/bookmarks-file :maxlevel . 2))
;;       org-refile-use-outline-path 'file
;;       org-outline-path-complete-in-steps nil)
;; 
;; (defun my/bookmark-triage ()
;;   "给当前书签打标签，然后 refile 到对应分类。"
;;   (interactive)
;;   (org-back-to-heading t)
;;   (org-set-tags-command)
;;   (org-refile))


;; #todo vulpea

(provide 'my-org-mode)
;;; my-org-mode.el ends here
