;;; init-ui-theme.el -*- lexical-binding: t; no-byte-compile: t; -*-

(use-package doom-themes
  :config
  (add-to-list 'custom-theme-load-path (expand-file-name "~/.emacs.d/theme"))

  (setq ;; 禁用粗体，否则org-mode的outline字体太难看
        doom-themes-enable-bold nil
        doom-themes-enable-italic t)

  (load-theme 'doom-deeper-blue t)
 
  ;; org-mode的序号带颜色显示
  (doom-themes-org-config)
  )

(use-package nerd-icons
  :defer t)
  
(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :init
  (unless after-init-time
    ;; prevent flash of unstyled modeline at startup
    (setq-default mode-line-format nil))

  (setq doom-modeline-bar-width 3)

  ;; Whether show `all-the-icons' or not (if nil nothing will be showed).
  (setq doom-modeline-icon t)

  (setq doom-modeline-minor-modes nil)
  
  (setq doom-modeline-lsp nil)
  (setq doom-modeline-mu4e nil)
  (setq doom-modeline-github nil)
  (setq doom-modeline-persp-name nil)
  (setq doom-modeline-irc nil)
  
  ;; 不显示evil state icon
  (setq doom-modeline-modal-icon nil)

  ;; 2026.03.09 新增
  ;; 同时修改 doom-modeline-core.el 的 doom-modeline-icon 函数
  ;; 把
  ;; (propertize text 'face `(:inherit ,face :inverse-video t)))
  ;; 改回：
  ;; (propertize text 'face face))
  (setq doom-modeline-modal-use-evil-tag t)

  ;; [2020-01-05 周日 21:56:42] 从find-file-hook看见有hook，去掉
  (setq doom-modeline-persp-name nil)

  (setq doom-modeline-buffer-file-name-style 'file-name)

  ;; 2026.01.24更新后新增的
  (setq doom-modeline-unicode-number nil)

  ;; 调用verify-visited-file-modtime过于频繁，cpu开销大，不显示buffer file state
  ;; 在文件发生变化时回多显示一个icon，如文件变化了多一个黄色icon提示文件有变化
  ;; 去掉后就只有文件名会变成红色.
  (setq doom-modeline-buffer-state-icon nil)
  :config
  ;; 列号是从0开始的。
  (column-number-mode +1)
  )

(provide 'init-ui-theme)
