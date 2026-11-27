;;; sedentary-reminder.el --- Remind you to get up and move -*- lexical-binding: t; -*-

;; Author: Gong
;; Keywords: convenience, health

;;; Commentary:
;;
;; 每工作 30 分钟提醒起来活动 3 分钟，活动结束后再进入下一个 30 分钟的工作
;; 周期，如此循环。提醒同时使用 Linux 桌面通知（走 D-Bus，niri/KDE/GNOME
;; 等合成器下都能用）和声音提示。
;;
;; 用法：
;;   (require 'sedentary-reminder)
;;   (sedentary-reminder-mode 1)         ; 开启
;;   M-x sedentary-reminder-mode         ; 或者手动切换
;;
;; 常用交互命令：
;;   M-x sedentary-reminder-toggle       开/关
;;   M-x sedentary-reminder-pause        暂停（比如开会时）
;;   M-x sedentary-reminder-resume       恢复暂停
;;   M-x sedentary-reminder-skip-break   跳过这次休息，直接开始下一个工作周期
;;
;; mode-line 上会显示当前阶段和倒计时，例如 "[坐 12:34]" 或 "[动 02:10]"。

;;; Code:

(require 'notifications)
(require 'cl-lib)

(defgroup sedentary-reminder nil
  "久坐提醒：定时提醒起来活动。"
  :group 'convenience
  :prefix "sedentary-reminder-")

;;;; 可配置项

(defcustom sedentary-reminder-work-duration (* 30 60)
  "一个工作阶段的时长，单位秒。到点后进入活动阶段。"
  :type 'integer
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-break-duration (* 3 60)
  "一个活动阶段的时长，单位秒。到点后回到工作阶段。"
  :type 'integer
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-play-sound t
  "非 nil 时，通知同时播放提示音。"
  :type 'boolean
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-break-sound-file nil
  "进入活动阶段时播放的音频文件路径。
为 nil 时使用系统蜂鸣音（`sedentary-reminder--beep'）。
支持 wav/ogg/mp3，取决于系统播放器。"
  :type '(choice (const :tag "系统蜂鸣音" nil) file)
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-work-sound-file nil
  "活动阶段结束、回到工作阶段时播放的音频文件路径。
为 nil 时使用系统蜂鸣音。"
  :type '(choice (const :tag "系统蜂鸣音" nil) file)
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-sound-players '("paplay" "pw-play" "mpv --no-video --really-quiet" "aplay" "ffplay -nodisp -autoexit -loglevel quiet")
  "按优先级尝试的外部播放命令列表（不含文件名参数）。
逐个用 `executable-find' 检测，取第一个可用的来播放音频文件。"
  :type '(repeat string)
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-notification-urgency 'critical
  "桌面通知的紧急程度：low / normal / critical。
critical 通常不会被通知栏自动淡出，比较适合这种提醒。"
  :type '(choice (const low) (const normal) (const critical))
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-work-message "该起来活动一下了，动 3 分钟吧。"
  "进入活动阶段时的通知正文。"
  :type 'string
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-break-message "活动时间结束，可以坐下继续工作了。"
  "活动阶段结束时的通知正文。"
  :type 'string
  :group 'sedentary-reminder)

(defcustom sedentary-reminder-lighter-format "[%s %s]"
  "mode-line 提示的格式串，依次填入阶段图标和倒计时 MM:SS。"
  :type 'string
  :group 'sedentary-reminder)

;;;; 内部状态

(defvar sedentary-reminder--state 'work
  "当前阶段：`work' 或 `break'。")

(defvar sedentary-reminder--phase-timer nil
  "驱动阶段切换的定时器对象。")

(defvar sedentary-reminder--tick-timer nil
  "每秒刷新 mode-line 倒计时用的定时器对象。")

(defvar sedentary-reminder--phase-end-time nil
  "当前阶段结束的时间点（`float-time' 值），用于计算倒计时。")

(defvar sedentary-reminder--paused nil
  "非 nil 时暂停，不再触发阶段切换，也不刷新倒计时。")

(defvar sedentary-reminder--paused-remaining nil
  "暂停时保存的剩余秒数，恢复时用来重新排定定时器。")

(defvar sedentary-reminder--cycle-count 0
  "今天已完成的“工作+活动”完整周期数。")

(defvar sedentary-reminder--cycle-count-day nil
  "`sedentary-reminder--cycle-count' 对应的日期，跨天时清零。")

(defvar sedentary-reminder-lighter ""
  "显示在 mode-line 上的字符串，由内部逻辑动态更新。")
(put 'sedentary-reminder-lighter 'risky-local-variable t)

;;;; 通知与声音

(defun sedentary-reminder--beep ()
  "退化方案：没有可用音频文件/播放器时用系统蜂鸣。"
  (let ((visible-bell nil)
        (ring-bell-function nil))
    (ding t)))

(defun sedentary-reminder--find-player ()
  "在 `sedentary-reminder-sound-players' 中找第一个可用的播放命令。
返回 (PROGRAM . ARGS) 或 nil。"
  (cl-loop for cmd in sedentary-reminder-sound-players
           for parts = (split-string cmd)
           when (executable-find (car parts))
           return (cons (car parts) (cdr parts))))

(defun sedentary-reminder--play-sound (file)
  "异步播放 FILE；FILE 为 nil 或播放失败时退化为蜂鸣音。"
  (when sedentary-reminder-play-sound
    (if (and file (file-exists-p file))
        (let ((player (sedentary-reminder--find-player)))
          (if player
              (condition-case err
                  (apply #'start-process
                         "sedentary-reminder-sound" nil
                         (car player) (append (cdr player) (list file)))
                (error
                 (message "sedentary-reminder: 播放失败 (%s)，改用蜂鸣音" err)
                 (sedentary-reminder--beep)))
            (sedentary-reminder--beep)))
      (sedentary-reminder--beep))))

(defun sedentary-reminder--notify (title message)
  "发送 Linux 桌面通知。优先走 D-Bus (`notifications-notify')，
不可用时退回 notify-send 命令行。"
  (condition-case err
      (notifications-notify
       :title title
       :body message
       :urgency (symbol-name sedentary-reminder-notification-urgency)
       :app-name "Emacs 久坐提醒"
       :timeout (if (eq sedentary-reminder-notification-urgency 'critical) 0 8000))
    (error
     (message "sedentary-reminder: D-Bus 通知失败 (%s)，改用 notify-send" err)
     (when (executable-find "notify-send")
       (start-process "sedentary-reminder-notify" nil
                       "notify-send"
                       "-u" (symbol-name sedentary-reminder-notification-urgency)
                       "-a" "Emacs 久坐提醒"
                       title message)))))

;;;; 周期计数（跨天清零）

(defun sedentary-reminder--maybe-reset-count ()
  (let ((today (format-time-string "%Y-%m-%d")))
    (unless (equal today sedentary-reminder--cycle-count-day)
      (setq sedentary-reminder--cycle-count 0
            sedentary-reminder--cycle-count-day today))))

;;;; 阶段调度：核心状态机

(defun sedentary-reminder--enter-break ()
  "进入活动阶段：通知 + 播放声音 + 安排 BREAK 秒后回到工作阶段。"
  (setq sedentary-reminder--state 'break)
  (sedentary-reminder--notify "起来动一动" sedentary-reminder-work-message)
  (sedentary-reminder--play-sound sedentary-reminder-break-sound-file)
  (sedentary-reminder--schedule-phase sedentary-reminder-break-duration
                                       #'sedentary-reminder--enter-work))

(defun sedentary-reminder--enter-work ()
  "进入工作阶段：通知（活动结束）+ 播放声音 + 安排 WORK 秒后进入活动阶段。"
  (when (eq sedentary-reminder--state 'break)
    (sedentary-reminder--maybe-reset-count)
    (cl-incf sedentary-reminder--cycle-count))
  (setq sedentary-reminder--state 'work)
  (sedentary-reminder--notify "活动结束" sedentary-reminder-break-message)
  (sedentary-reminder--play-sound sedentary-reminder-work-sound-file)
  (sedentary-reminder--schedule-phase sedentary-reminder-work-duration
                                       #'sedentary-reminder--enter-break))

(defun sedentary-reminder--schedule-phase (seconds next-fn)
  "SECONDS 秒后调用 NEXT-FN，并记录该阶段的结束时间用于倒计时显示。"
  (when (timerp sedentary-reminder--phase-timer)
    (cancel-timer sedentary-reminder--phase-timer))
  (setq sedentary-reminder--phase-end-time (+ (float-time) seconds))
  (setq sedentary-reminder--phase-timer
        (run-at-time seconds nil next-fn)))

;;;; mode-line 倒计时

(defun sedentary-reminder--update-lighter ()
  "刷新 `sedentary-reminder-lighter'，每秒调用一次。"
  (if (not sedentary-reminder--phase-end-time)
      (setq sedentary-reminder-lighter "")
    (let* ((remaining (max 0 (round (- sedentary-reminder--phase-end-time (float-time)))))
           (mm (/ remaining 60))
           (ss (% remaining 60))
           (icon (cond (sedentary-reminder--paused "暂停")
                       ((eq sedentary-reminder--state 'break) "动")
                       (t "坐"))))
      (setq sedentary-reminder-lighter
            (format sedentary-reminder-lighter-format
                    icon (format "%02d:%02d" mm ss)))))
  (force-mode-line-update t))

;;;; 暂停 / 恢复 / 跳过

(defun sedentary-reminder-pause ()
  "暂停提醒（例如开会时），不取消已经过去的进度。"
  (interactive)
  (if sedentary-reminder--paused
      (message "sedentary-reminder: 已经处于暂停状态")
    (setq sedentary-reminder--paused-remaining
          (when sedentary-reminder--phase-end-time
            (max 1 (- sedentary-reminder--phase-end-time (float-time)))))
    (when (timerp sedentary-reminder--phase-timer)
      (cancel-timer sedentary-reminder--phase-timer))
    (setq sedentary-reminder--phase-timer nil)
    (setq sedentary-reminder--paused t)
    (message "sedentary-reminder: 已暂停，M-x sedentary-reminder-resume 恢复")))

(defun sedentary-reminder-resume ()
  "从暂停中恢复，按暂停前剩余时间继续当前阶段。"
  (interactive)
  (if (not sedentary-reminder--paused)
      (message "sedentary-reminder: 当前未暂停")
    (setq sedentary-reminder--paused nil)
    (let ((next-fn (if (eq sedentary-reminder--state 'work)
                        #'sedentary-reminder--enter-break
                      #'sedentary-reminder--enter-work)))
      (sedentary-reminder--schedule-phase
       (or sedentary-reminder--paused-remaining sedentary-reminder-work-duration)
       next-fn))
    (message "sedentary-reminder: 已恢复")))

(defun sedentary-reminder-skip-break ()
  "跳过当前阶段，立即切换到下一阶段（比如提前结束活动）。"
  (interactive)
  (if (eq sedentary-reminder--state 'break)
      (sedentary-reminder--enter-work)
    (sedentary-reminder--enter-break)))

;;;; minor mode 定义

;;;###autoload
(define-minor-mode sedentary-reminder-mode
  "全局久坐提醒：每 30 分钟提醒起来活动 3 分钟，循环往复。"
  :global t
  :lighter (:eval sedentary-reminder-lighter)
  :group 'sedentary-reminder
  (if sedentary-reminder-mode
      (progn
        (setq sedentary-reminder--state 'work
              sedentary-reminder--paused nil)
        (sedentary-reminder--maybe-reset-count)
        (sedentary-reminder--schedule-phase sedentary-reminder-work-duration
                                             #'sedentary-reminder--enter-break)
        (setq sedentary-reminder--tick-timer
              (run-at-time 0 1 #'sedentary-reminder--update-lighter))
        (message "sedentary-reminder: 已开启，每 %d 分钟工作 + %d 分钟活动"
                 (/ sedentary-reminder-work-duration 60)
                 (/ sedentary-reminder-break-duration 60)))
    (when (timerp sedentary-reminder--phase-timer)
      (cancel-timer sedentary-reminder--phase-timer))
    (when (timerp sedentary-reminder--tick-timer)
      (cancel-timer sedentary-reminder--tick-timer))
    (setq sedentary-reminder--phase-timer nil
          sedentary-reminder--tick-timer nil
          sedentary-reminder--phase-end-time nil
          sedentary-reminder-lighter "")
    (message "sedentary-reminder: 已关闭")))

;;;###autoload
(defun sedentary-reminder-toggle ()
  "切换 `sedentary-reminder-mode'。"
  (interactive)
  (sedentary-reminder-mode 'toggle))

(provide 'sedentary-reminder)
;;; sedentary-reminder.el ends here
