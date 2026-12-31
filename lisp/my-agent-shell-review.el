;;; my-agent-shell-review.el --- Long reply review with card overlays -*- lexical-binding: t; -*-

;; Review long agent replies in read-only markdown buffers with comment/reply
;; cards stored in sidecar .cards.el files (base .md never modified).
;;
;; Commands / keys:
;;   M-x my-agent-shell-review/open         (C-c r o) open last agent reply for review
;;   M-x my-agent-shell-review/open-recent  (C-c r l) open a recent review file (newest first)
;; Inside a review buffer (single-letter keys):
;;   c comment, e edit, a append follow-up, s submit, TAB toggle card,
;;   E/C expand/collapse all, v toggle markup hiding, l recent list,
;;   q close window only, Q close window and kill buffer, ? help.

(require 'subr-x)
(require 'map)

;; External functions/hooks provided by agent-shell / shell-maker (loaded on demand).
(declare-function agent-shell--shell-buffer "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell--read-shell-buffer "agent-shell")
(declare-function agent-shell--buffer-markdown-substring "agent-shell")
(declare-function agent-shell-markdown-reconstruct "agent-shell-markdown")
(declare-function agent-shell-insert "agent-shell")
(declare-function markdown-mode "markdown-mode")
(declare-function markdown-toggle-markup-hiding "markdown-mode")
(defvar shell-maker-finish-output-hook)

(require 'subr-x)

(defvar my-agent-shell-review/directory (expand-file-name "~/.emacs.d/reviews/")
  "Directory where review markdown files are saved (one file per reply).")

(defvar my-agent-shell-review/user-emoji "🧑"
  "Emoji displayed for user comments / follow-up turns on cards.")

(defvar my-agent-shell-review/bot-emoji "🤖"
  "Emoji displayed for agent replies on cards.")

(defvar my-agent-shell-review/anchor-emoji "💬"
  "Inline emoji placed at the end of highlighted anchor lines.")

(defface my-agent-shell-review/quote-face
  '((t :foreground "#8fa89b" :slant italic))
  "Face for quoted anchor text inside review cards.")

(defface my-agent-shell-review/comment-face
  '((t :foreground "#e6b450" :weight bold))
  "Face for comment label inside review cards.")

(defface my-agent-shell-review/reply-face
  '((t :foreground "#7ec8e3" :weight bold))
  "Face for reply label inside review cards.")

(defface my-agent-shell-review/rail-face
  '((t :foreground "#5f8f8f"))
  "Face for the vertical rail and hints of review cards.")

(defface my-agent-shell-review/anchor-face
  '((t :background "#363c36" :extend t))
  "Background highlight face for base lines that carry comment cards.")

(defvar-local my-agent-shell-review/--shell-buffer nil
  "Source agent-shell buffer this review buffer belongs to.")

(defvar-local my-agent-shell-review/--buffer-p nil
  "Non-nil in buffers managed by my-agent-shell-review.")

(defvar-local my-agent-shell-review/--cards nil
  "List of comment card plists:
(:id N :start S :end E :quote STR :text STR :replies LIST :expanded BOOL).")

(defvar-local my-agent-shell-review/--overlays nil
  "Display overlays currently showing review cards.")

(defvar-local my-agent-shell-review/--jobs nil
  "Pending review jobs in a shell buffer:
each is (:review-buf B :start-pos P :id-map ((BATCH-NUM . CARD-ID) ...)).")

(defvar my-agent-shell-review/--instructions
  (concat "下面是我对你刚才那段回复的逐条批注。请认真回答每条问题、讨论相关观点，"
          "除非我明确要求，否则不要修改任何文件。\n"
          "严格按以下分隔符格式逐条输出，编号与下面给定的评论编号一致；"
          "不要加开场白或结束语，也不要把整体包进代码块（回复正文本身可以用 markdown）：\n\n"
          "===REPLY 编号===\n"
          "这里写对该评论的回复\n"
          "===END===\n\n"
          "需要回复的评论：\n\n")
  "Instruction header prepended to a review submission.")

(defun my-agent-shell-review/--find-shell (&optional preferred)
  "Return an agent-shell buffer to talk to."
  (or (and (buffer-live-p preferred) preferred)
      (and (derived-mode-p 'agent-shell-mode) (current-buffer))
      (and (fboundp 'agent-shell--shell-buffer)
           (agent-shell--shell-buffer :no-error t :no-create t))
      (let ((bs (and (fboundp 'agent-shell-buffers) (agent-shell-buffers))))
        (cond ((null bs) (user-error "没有打开的 agent-shell"))
              ((= (length bs) 1) (car bs))
              (t (agent-shell--read-shell-buffer
                  :prompt "选择 agent-shell: " :buffers bs))))))

;; ---------- Card storage ----------

(defun my-agent-shell-review/--sort-cards (cards)
  (sort cards (lambda (a b) (< (plist-get a :start) (plist-get b :start)))))

(defun my-agent-shell-review/--sidecar-file (&optional buf)
  (let ((f (with-current-buffer (or buf (current-buffer)) buffer-file-name)))
    (and f (concat f ".cards.el"))))

(defun my-agent-shell-review/--save-cards (&optional buf)
  (let ((buf (or buf (current-buffer))))
    (when-let* ((file (my-agent-shell-review/--sidecar-file buf)))
      (let ((cards (with-current-buffer buf (copy-tree my-agent-shell-review/--cards)))
            (print-length nil)
            (print-level nil)
            (print-circle nil)
            (coding-system-for-write 'utf-8))
        (with-temp-buffer
          (prin1 cards (current-buffer))
          (write-region (point-min) (point-max) file nil 'silent))))))

(defun my-agent-shell-review/--load-cards (&optional buf)
  (let* ((buf (or buf (current-buffer)))
         (file (my-agent-shell-review/--sidecar-file buf))
         (cards (when (and file (file-exists-p file))
                  (with-temp-buffer
                    (let ((coding-system-for-read 'utf-8))
                      (insert-file-contents file))
                    (goto-char (point-min))
                    (read (current-buffer))))))
    (with-current-buffer buf
      (setq my-agent-shell-review/--cards (and (listp cards) (my-agent-shell-review/--sort-cards cards))))))

;; ---------- Card overlay display ----------

(defun my-agent-shell-review/--styled-line (body cont-prefix)
  "Tag line BODY so line-prefix is empty and wrap aligns to CONT-PREFIX."
  (let ((props `(line-prefix "" wrap-prefix ,cont-prefix)))
    (add-text-properties 0 (length body) props body)
    body))

(defun my-agent-shell-review/--quote-long-p (card)
  "Whether CARD's quote is long enough to fold into a summary."
  (let* ((quote (or (plist-get card :quote) ""))
         (qlines (seq-remove (lambda (s) (string-blank-p s)) (split-string quote "\n")))
         (plain (mapconcat (lambda (s) (string-trim s)) qlines " ")))
    (or (> (length qlines) 2) (> (length plain) 80))))

(defun my-agent-shell-review/--render-md-string (str)
  "Render markdown STR into a propertized display string with markup hidden."
  (require 'markdown-mode nil t)
  (if (not (fboundp 'markdown-mode))
      str
    (with-temp-buffer
      (let ((inhibit-message t))
        (markdown-mode)
        (setq-local markdown-hide-markup t)
        (setq-local markdown-fontify-code-blocks-natively nil)
        (add-to-invisibility-spec 'markdown-markup)
        (insert str)
        (font-lock-mode 1)
        (font-lock-ensure))
      (let ((out (buffer-string)) (pos 0))
        (while (< pos (length out))
          (let ((next (next-property-change pos out (length out))))
            (dolist (p '(keymap read-only fontified line-prefix wrap-prefix))
              (remove-text-properties pos next (list p nil) out))
            (setq pos next)))
        out))))

(defun my-agent-shell-review/--push-md-lines (lines md-string first-prefix cont-prefix)
  "Append rendered MD-STRING lines onto LINES with uniform column alignment."
  (let ((rlines (split-string md-string "\n")))
    (push (my-agent-shell-review/--styled-line (concat first-prefix (car rlines)) cont-prefix) lines)
    (dolist (rest (cdr rlines))
      (unless (string-blank-p rest)
        (push (my-agent-shell-review/--styled-line (concat cont-prefix rest) cont-prefix) lines)))
    lines))

(defun my-agent-shell-review/--turn-lines (lines user-text replies)
  "Append one user turn (USER-TEXT) and its REPLIES onto LINES using emoji.
All first lines and continuation lines of a turn share one text column."
  (let* ((cont-prefix (propertize "  ▎    " 'face 'my-agent-shell-review/rail-face))
         ;; cont-prefix has width 7 (rail width 1 + 6 spaces incl. before it)
         ;; first-prefix = "  ▎ " + emoji(width 2) + " " = width 7
         (user-prefix (concat (propertize "  ▎ " 'face 'my-agent-shell-review/rail-face)
                              my-agent-shell-review/user-emoji " "))
         (bot-prefix (concat (propertize "  ▎ " 'face 'my-agent-shell-review/rail-face)
                             my-agent-shell-review/bot-emoji " ")))
    (setq lines
          (my-agent-shell-review/--push-md-lines
           lines (replace-regexp-in-string "\n+" " " (my-agent-shell-review/--render-md-string user-text))
           user-prefix cont-prefix))
    (dolist (rep replies)
      (setq lines
            (my-agent-shell-review/--push-md-lines
             lines (my-agent-shell-review/--render-md-string rep)
             bot-prefix cont-prefix)))
    lines))

(defun my-agent-shell-review/--card-display (card)
  "Build propertized overlay string for CARD (thread turns only, no quote repeat)."
  (let* ((id (plist-get card :id))
         (lines (my-agent-shell-review/--turn-lines nil (plist-get card :text) (plist-get card :replies))))
    (dolist (f (plist-get card :followups))
      (setq lines (my-agent-shell-review/--turn-lines lines (plist-get f :text) (plist-get f :replies))))
    (let ((s (concat (mapconcat #'identity (nreverse lines) "\n") "\n")))
      (add-text-properties 0 (length s) `(my-agent-shell-review-card-id ,id line-prefix "") s)
      s)))

(defun my-agent-shell-review/--strip-text (card)
  "Return preview text for a collapsed CARD strip."
  (let* ((orig (plist-get card :text))
         (f (seq-find (lambda (f) (null (plist-get f :replies))) (plist-get card :followups))))
    (if (null (plist-get card :replies))
        orig
      (if f (plist-get f :text) orig))))

(defun my-agent-shell-review/--card-strip (card pending-ids)
  "Build a 1-line collapsed strip for CARD with status dot."
  (let* ((id (plist-get card :id))
         (pending-p (memq id pending-ids))
         (dot (if pending-p (propertize "● " 'face 'warning)
                (propertize "✓ " 'face 'success)))
         (qprefix (concat (propertize "  ▎" 'face 'my-agent-shell-review/rail-face) " "))
         (raw (string-trim (replace-regexp-in-string "\n+" " " (my-agent-shell-review/--strip-text card))))
         (short (if (> (length raw) 42) (concat (substring raw 0 42) "…") raw))
         (nrep (length (plist-get card :replies)))
         (hint (when (and (not pending-p) (> nrep 0))
                 (propertize (format "  (%d 轮回复)" nrep) 'face 'my-agent-shell-review/rail-face))))
    (let ((body (concat qprefix dot "🧑 "
                        (replace-regexp-in-string "\n+" " " (my-agent-shell-review/--render-md-string short))
                        (or hint ""))))
      (concat (my-agent-shell-review/--styled-line body qprefix) "\n"))))

(defun my-agent-shell-review/--card-view (card pending-ids)
  (if (plist-get card :folded)
      (my-agent-shell-review/--card-strip card pending-ids)
    (my-agent-shell-review/--card-display card)))

(defun my-agent-shell-review/--render-cards (&optional buf)
  "Re-render card display overlays in review buffer BUF."
  (with-current-buffer (or buf (current-buffer))
    (save-restriction
      (widen)
      (mapc #'delete-overlay my-agent-shell-review/--overlays)
      (setq my-agent-shell-review/--overlays nil)
      (let ((pending-ids (delete-dups
                          (mapcar (lambda (it) (car (plist-get it :key)))
                                  (my-agent-shell-review/--pending-items)))))
        (dolist (card (my-agent-shell-review/--sort-cards my-agent-shell-review/--cards))
          (let* ((start (min (point-max) (max (point-min) (or (plist-get card :start) (point-min)))))
                 (pos (min (point-max) (max (point-min) (or (plist-get card :end) start))))
                 (hl-end (save-excursion
                           (goto-char (if (and (> pos start)
                                               (eq (char-after (1- pos)) ?\n))
                                          (1- pos)
                                        pos))
                           (max start (line-end-position))))
                 (hl-ov (make-overlay start (max start hl-end) (current-buffer)))
                 (ov (make-overlay pos pos (current-buffer))))
            ;; Background highlight on original anchor lines + inline emoji at line end.
            (overlay-put hl-ov 'face 'my-agent-shell-review/anchor-face)
            (overlay-put hl-ov 'after-string (concat " " my-agent-shell-review/anchor-emoji))
            (overlay-put hl-ov 'priority 30)
            ;; Card thread/strip drawn below anchor lines.
            (overlay-put ov 'my-agent-shell-review-card t)
            (overlay-put ov 'my-agent-shell-review-card-id (plist-get card :id))
            (overlay-put ov 'before-string (my-agent-shell-review/--card-view card pending-ids))
            (overlay-put ov 'priority 50)
            (push hl-ov my-agent-shell-review/--overlays)
            (push ov my-agent-shell-review/--overlays)))))))

(defun my-agent-shell-review/--find-card (id)
  (seq-find (lambda (c) (= (plist-get c :id) id)) my-agent-shell-review/--cards))

(defun my-agent-shell-review/--card-at-point ()
  "Find the card nearest to or containing point."
  (or (when-let* ((cid (get-text-property (point) 'my-agent-shell-review-card-id)))
        (my-agent-shell-review/--find-card cid))
      (let ((ov (seq-find (lambda (o) (overlay-get o 'my-agent-shell-review-card))
                          (overlays-in
                           (max (point-min) (1- (point)))
                           (min (point-max) (1+ (point)))))))

        (and ov (my-agent-shell-review/--find-card (overlay-get ov 'my-agent-shell-review-card-id))))
      (let ((containing (seq-find (lambda (c)
                                    (and (<= (plist-get c :start) (point))
                                         (<= (point) (plist-get c :end))))
                                  my-agent-shell-review/--cards)))
        (or containing
            (car (sort (copy-sequence my-agent-shell-review/--cards)
                       (lambda (a b)
                         (< (abs (- (point) (plist-get a :end)))
                            (abs (- (point) (plist-get b :end)))))))))))

;; ---------- Minor mode & opening files ----------

(defvar my-agent-shell-review-mode-map)
(setq my-agent-shell-review-mode-map
      (let ((map (make-sparse-keymap)))
        (define-key map (kbd "c") #'my-agent-shell-review/comment)
        (define-key map (kbd "e") #'my-agent-shell-review/edit-comment)
        (define-key map (kbd "a") #'my-agent-shell-review/append-comment)
        (define-key map (kbd "s") #'my-agent-shell-review/submit)
        (define-key map (kbd "TAB") #'my-agent-shell-review/toggle-card)
        (define-key map [tab] #'my-agent-shell-review/toggle-card)
        (define-key map (kbd "E") #'my-agent-shell-review/expand-all)
        (define-key map (kbd "C") #'my-agent-shell-review/collapse-all)
        (define-key map (kbd "v") #'my-agent-shell-review/toggle-markup)
        (define-key map (kbd "q") #'quit-window)
        (define-key map (kbd "Q") #'my-agent-shell-review/kill-review)
        (define-key map (kbd "j") #'next-line)
        (define-key map (kbd "k") #'previous-line)
        (define-key map (kbd "l") #'my-agent-shell-review/open-recent)
        (define-key map (kbd "?") #'my-agent-shell-review/help)
        map))

(define-minor-mode my-agent-shell-review-mode
  "Minor mode for reviewing long agent replies with card overlays."
  :lighter " Review"
  :keymap my-agent-shell-review-mode-map
  (if my-agent-shell-review-mode
      (progn
        (setq my-agent-shell-review/--buffer-p t)
        (setq-local markdown-header-scaling nil)
        (visual-line-mode 1)
        (add-to-invisibility-spec 'markdown-markup)
        (when (boundp 'markdown-hide-markup) (setq-local markdown-hide-markup t))
        (when (boundp 'markdown-fontify-code-blocks-natively)
          (setq-local markdown-fontify-code-blocks-natively t))
        (when (fboundp 'font-lock-flush) (font-lock-flush))
        (when (fboundp 'font-lock-ensure) (font-lock-ensure))
        (my-agent-shell-review/--load-cards)
        (my-agent-shell-review/--render-cards)
        (read-only-mode 1))
    (mapc #'delete-overlay my-agent-shell-review/--overlays)
    (setq my-agent-shell-review/--overlays nil my-agent-shell-review/--cards nil my-agent-shell-review/--buffer-p nil)
    (read-only-mode -1)))

(defun my-agent-shell-review/--maybe-enable-mode ()
  "Enable `my-agent-shell-review-mode' for files in review dir.

Files under `my-agent-shell-review/directory'."
  (when (and buffer-file-name
             (string-prefix-p (file-truename my-agent-shell-review/directory)
                              (file-truename buffer-file-name)))
    (my-agent-shell-review-mode 1)))

(add-hook 'find-file-hook #'my-agent-shell-review/--maybe-enable-mode)

(defun my-agent-shell-review/--close-other-windows (keep-buf)
  "Close windows in the selected frame showing review buffers other than KEEP-BUF."
  (dolist (w (window-list (selected-frame)))
    (let ((b (window-buffer w)))
      (when (and (not (eq b keep-buf))
                 (buffer-live-p b)
                 (buffer-local-value 'my-agent-shell-review/--buffer-p b))
        (if (> (count-windows (window-frame w)) 1)
            (ignore-errors (delete-window w))
          (with-selected-window w (bury-buffer)))))))

(defun my-agent-shell-review/open-recent ()
  "Pick a recent review file (most recently modified first) and open it."
  (interactive)
  (let ((files (when (file-directory-p my-agent-shell-review/directory)
                 (directory-files my-agent-shell-review/directory t "\\.md\\'"))))
    (unless files
      (user-error "还没有保存过任何 review 文件"))
    (setq files (sort files (lambda (a b) (file-newer-than-file-p a b))))
    (let* ((names (mapcar #'file-name-nondirectory files))
           (collection
            (lambda (string pred action)
              (if (eq action 'metadata)
                  '(metadata (display-sort-function . identity))
                (complete-with-action action names string pred))))
           (choice (completing-read "打开 review（最新在前）: " collection nil t))
           (file (nth (seq-position names choice) files)))
      (my-agent-shell-review/open-file file))))

(defun my-agent-shell-review/open-file (file)
  "Open review FILE in the current window (no split), in review mode."
  (let ((buf (find-file-noselect file)))
    (switch-to-buffer buf)))

(defun my-agent-shell-review/kill-review ()
  "Close windows showing this review buffer and kill the buffer itself.
The underlying .md and .cards.el files on disk are left untouched."
  (interactive)
  (let ((buf (current-buffer)))
    (unless (buffer-local-value 'my-agent-shell-review/--buffer-p buf)
      (user-error "当前不是 review buffer"))
    (quit-windows-on buf)
    (kill-buffer buf)
    (message "Review buffer 已 kill（标记为已处理；磁盘文件保留，可用 C-c r l 找回）")))

(defun my-agent-shell-review/help ()
  "Show key bindings and workflow for my-agent-shell-review buffers."
  (interactive)
  (with-help-window "*my-agent-shell-review help*"
    (princ "my-agent-shell-review: 长回复审阅（卡片模式）\n")
    (princ "==============================\n\n")
    (princ "按键（审阅 buffer 内）：\n")
    (princ "  c     添加评论卡片：选中几行或停在当前行，在 minibuffer 输入内容\n")
    (princ "  a     在当前卡片下追加一轮追问（人图标跟在已有机器人回复后面）\n")
    (princ "  e     修改当前卡片首条评论的文字\n")
    (princ "  TAB   展开/折叠当前这一张卡（不互斥，不影响其他卡片）\n")
    (princ "  E/C   E 展开全部卡片；C 全部折叠成 1 行摘要条\n")
    (princ "  v     切换 markdown 渲染视图 / 原始标记视图\n")
    (princ "  s     提交未回复项：本批自动展开、旧批次自动折叠，回复回填\n")
    (princ "  l     从最近的 review 文件中挑一个打开（最新在前）\n")
    (princ "  q     只关闭审阅窗口（保留 buffer 和文件）\n")
    (princ "  Q     关闭窗口并 kill 该 review buffer（视为已读完/resolve；磁盘文件保留）\n")
    (princ "  j/k   向下 / 向上移动一行\n")
    (princ "  ?     显示本帮助窗口\n\n")
    (princ (format "图标：%s 是我的评论/追问，%s 是 agent 回复；● 待回复，✓ 已回复。长引用一行摘要。\n"
                   my-agent-shell-review/user-emoji my-agent-shell-review/bot-emoji))
    (princ "说明：底稿 .md 永远只保存原始回复纯文本；\n")
    (princ "评论与回复存在同名 .cards.el 附属文件里，用卡片形式画在原文下方。")))

;; ---------- Extraction from chat ----------

(defun my-agent-shell-review/--extract-message-markdown (beg end)
  "Return markdown of assistant message bodies in [BEG, END).
Skips thinking traces and tool calls via fragment block ids."
  (let ((pos beg) (ranges nil) (cur-start nil) (cur-qid nil))
    (while (< pos end)
      (let* ((section (get-text-property pos 'agent-shell-ui-section))
             (state (get-text-property pos 'agent-shell-ui-state))
             (raw-qid (and (eq section 'body) (map-elt state :qualified-id)))
             (qid (and raw-qid (string-suffix-p "-agent_message_chunk" raw-qid) raw-qid))
             (next (min (or (next-single-property-change pos 'agent-shell-ui-section nil end) end)
                        (or (next-single-property-change pos 'agent-shell-ui-state nil end) end))))
        (unless (equal qid cur-qid)
          (when cur-start (push (cons cur-start pos) ranges))
          (setq cur-qid qid cur-start (and qid pos)))
        (setq pos next)))
    (when cur-start (push (cons cur-start pos) ranges))
    (when ranges
      (string-trim
       (mapconcat (lambda (r)
                    (string-trim
                     (agent-shell-markdown-reconstruct (car r) (cdr r))))
                  (nreverse ranges)
                  "\n\n")))))

(defun my-agent-shell-review/--turn-beg ()
  "Return start position of text after the latest prompt end marker."
  (save-excursion
    (goto-char (point-max))
    (if (re-search-backward "<shell-maker-end-of-prompt>" nil t)
        (match-end 0)
      (point-min))))

(defun my-agent-shell-review/--block-ids-in (beg end)
  "Return distinct fragment qualified-ids seen in [BEG, END)."
  (let ((pos beg) ids)
    (while (< pos end)
      (let* ((state (get-text-property pos 'agent-shell-ui-state))
             (qid (and state (map-elt state :qualified-id))))
        (when (and qid (not (member qid ids))) (push qid ids))
        (setq pos (min (or (next-single-property-change pos 'agent-shell-ui-state nil end) end)
                       end))))
    (nreverse ids)))

(defun my-agent-shell-review/open ()
  "Open the last agent reply text (or active region) in a review buffer.
The base .md file contains only the pure reply text and is kept read-only."
  (interactive)
  (let* ((shell (my-agent-shell-review/--find-shell))
         (text
          (with-current-buffer shell
            (save-excursion
              (let* ((has-region (use-region-p))
                     (beg (if has-region (region-beginning) (my-agent-shell-review/--turn-beg)))
                     (end (if has-region (region-end) (point-max)))
                     (msg-md (and (not has-region)
                                  (fboundp 'agent-shell-markdown-reconstruct)
                                  (my-agent-shell-review/--extract-message-markdown beg end))))
                (deactivate-mark)
                (cond (msg-md msg-md)
                      (has-region
                       (agent-shell--buffer-markdown-substring beg end))
                      (t
                       (user-error "未识别到消息正文片段；当前区间 block 状态: %s"
                                   (let ((s (my-agent-shell-review/--block-ids-in beg end)))
                                     (if s (mapconcat #'identity s ", ") "(无状态属性)"))))))))))
    (when (string-blank-p text)
      (user-error "没有可审阅的输出"))
    (make-directory my-agent-shell-review/directory t)
    (let* ((base (format-time-string "review-%Y%m%d-%H%M%S"))
           (file (expand-file-name (concat base ".md") my-agent-shell-review/directory))
           (n 1))
      (while (file-exists-p file)
        (setq file (expand-file-name (format "%s-%d.md" base n) my-agent-shell-review/directory))
        (setq n (1+ n)))
      (let ((buf (find-file-noselect file)))
        (with-current-buffer buf
          (when (fboundp 'markdown-mode) (markdown-mode))
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (string-trim text) "\n"))
          (goto-char (point-min))
          (setq my-agent-shell-review/--cards nil)
          (my-agent-shell-review/--setup-buffer shell)
          (save-buffer))
        (my-agent-shell-review/open-file file)))))

(defun my-agent-shell-review/--setup-buffer (shell-buf)
  "Apply review-buffer local settings, linking to SHELL-BUF."
  (my-agent-shell-review-mode 1)
  (setq my-agent-shell-review/--shell-buffer shell-buf)
  (my-agent-shell-review/--render-cards))

;; ---------- Card commands ----------

(defun my-agent-shell-review/comment ()
  "Prompt for a comment and store it as an overlay card below anchor lines."
  (interactive)
  (let* ((has-r (use-region-p))
         (beg (if has-r (region-beginning) (line-beginning-position)))
         (end (if has-r (region-end) (line-end-position)))
         (end (if (and (> end beg) (save-excursion (goto-char end) (bolp)))
                  (1- end) end))
         (lbeg (save-excursion (goto-char beg) (line-beginning-position)))
         (lend (save-excursion (goto-char end) (line-end-position)))
         (quote-text (buffer-substring-no-properties lbeg lend))
         (after-pos (min (point-max) (1+ lend)))
         (max-id (apply #'max 0 (mapcar (lambda (c) (plist-get c :id)) my-agent-shell-review/--cards))))
    (deactivate-mark)
    (when (string-blank-p quote-text)
      (user-error "当前选中/所在是空行，请移到正文行再按 c"))
    (let ((input (string-trim (read-string "评论: "))))
      (when (string-empty-p input)
        (user-error "评论为空，未添加"))
      (push (list :id (1+ max-id)
                  :start lbeg :end after-pos
                  :quote quote-text :text input
                  :replies nil :folded t)
            my-agent-shell-review/--cards)
      (setq my-agent-shell-review/--cards (my-agent-shell-review/--sort-cards my-agent-shell-review/--cards))
      (my-agent-shell-review/--save-cards)
      (my-agent-shell-review/--render-cards)
      (message "已添加评论（%d 条待提交），按 s 提交"
               (length (my-agent-shell-review/--pending-items))))))

(defun my-agent-shell-review/append-comment ()
  "Append a follow-up user turn onto the card at or near point."
  (interactive)
  (let ((card (my-agent-shell-review/--card-at-point)))
    (unless card (user-error "附近没有评论卡片"))
    (let ((input (string-trim (read-string "追加评论: "))))
      (when (string-empty-p input) (user-error "评论为空，未添加"))
      (let ((id (plist-get card :id)))
        (setq my-agent-shell-review/--cards
              (mapcar (lambda (c)
                        (when (= (plist-get c :id) id)
                          (setq c (copy-sequence c))
                          (plist-put c :followups
                                     (append (plist-get c :followups)
                                             (list (list :text input :replies nil)))))
                        c)
                      my-agent-shell-review/--cards)))
      (my-agent-shell-review/--save-cards)
      (my-agent-shell-review/--render-cards)
      (message "已在卡片下追加一轮追问（%d 条待提交），按 s 提交"
               (length (my-agent-shell-review/--pending-items))))))

(defun my-agent-shell-review/edit-comment ()
  "Edit the text of the comment card at or near point."
  (interactive)
  (let ((card (my-agent-shell-review/--card-at-point)))
    (unless card (user-error "附近没有评论卡片"))
    (let ((id (plist-get card :id))
          (input (string-trim (read-string "修改评论: " (plist-get card :text)))))
      (when (string-empty-p input) (user-error "评论不能为空"))
      (setq my-agent-shell-review/--cards
            (mapcar (lambda (c)
                      (when (= (plist-get c :id) id)
                        (setq c (copy-sequence c))
                        (plist-put c :text input))
                      c)
                    my-agent-shell-review/--cards))
      (my-agent-shell-review/--save-cards)
      (my-agent-shell-review/--render-cards)
      (message "已更新卡片评论 #%d" id))))

(defun my-agent-shell-review/--set-folded-all (folded)
  (setq my-agent-shell-review/--cards
        (mapcar (lambda (c)
                  (setq c (copy-sequence c))
                  (plist-put c :folded folded)
                  c)
                my-agent-shell-review/--cards)))

(defun my-agent-shell-review/toggle-card ()
  "Toggle fold/expand ONLY the card at or near point (non-exclusive)."
  (interactive)
  (let ((card (my-agent-shell-review/--card-at-point)))
    (unless card (user-error "附近没有评论卡片"))
    (let* ((id (plist-get card :id))
           (new-cards
            (mapcar (lambda (c)
                      (when (= (plist-get c :id) id)
                        (setq c (copy-sequence c))
                        (plist-put c :folded (not (plist-get c :folded))))
                      c)
                    my-agent-shell-review/--cards)))
      (setq my-agent-shell-review/--cards new-cards)
      (my-agent-shell-review/--save-cards)
      (my-agent-shell-review/--render-cards)
      (message "卡片已%s"
               (if (plist-get (my-agent-shell-review/--find-card id) :folded)
                   "折叠成 1 行摘要"
                 "展开")))))

(defun my-agent-shell-review/expand-all ()
  "Expand all comment cards."
  (interactive)
  (my-agent-shell-review/--set-folded-all nil)
  (my-agent-shell-review/--save-cards)
  (my-agent-shell-review/--render-cards))

(defun my-agent-shell-review/collapse-all ()
  "Collapse all comment cards to 1-line summary strips."
  (interactive)
  (my-agent-shell-review/--set-folded-all t)
  (my-agent-shell-review/--save-cards)
  (my-agent-shell-review/--render-cards))

(defun my-agent-shell-review/--apply-submit-folds (submitted-card-ids)
  "Unfold cards in SUBMITTED-CARD-IDS and fold older cards into 1-line strips."
  (setq my-agent-shell-review/--cards
        (mapcar (lambda (c)
                  (setq c (copy-sequence c))
                  (plist-put c :folded
                             (not (memq (plist-get c :id) submitted-card-ids)))
                  c)
                my-agent-shell-review/--cards))
  (my-agent-shell-review/--save-cards)
  (my-agent-shell-review/--render-cards))

(defun my-agent-shell-review/toggle-markup ()
  "Toggle markdown markup hiding (rendered view vs raw markdown)."
  (interactive)
  (if (fboundp 'markdown-toggle-markup-hiding)
      (progn
        (markdown-toggle-markup-hiding 'toggle)
        (when (fboundp 'font-lock-flush) (font-lock-flush))
        (when (fboundp 'font-lock-ensure) (font-lock-ensure)))
    (message "markdown-mode 不可用")))

;; ---------- Submission & reply delivery ----------

(defun my-agent-shell-review/--pending-items ()
  "Return unanswered turns (original + followups) with their target locations."
  (let (out)
    (dolist (c (my-agent-shell-review/--sort-cards my-agent-shell-review/--cards))
      (let* ((cid (plist-get c :id))
             (idx 0)
             (prev-text (plist-get c :text))
             (prev-reply (car (last (plist-get c :replies)))))
        (when (null (plist-get c :replies))
          (push (list :key (cons cid nil) :quote (plist-get c :quote)
                      :text (plist-get c :text) :context nil)
                out))
        (dolist (f (plist-get c :followups))
          (let ((cur-reply (car (last (plist-get f :replies)))))
            (when (null (plist-get f :replies))
              (push (list :key (cons cid idx) :quote (plist-get c :quote)
                          :text (plist-get f :text)
                          :context (format "这是同一卡片下的追问。上一轮评论：%s\n上一轮回复：%s"
                                           prev-text (or prev-reply "（尚未回复）")))
                    out))
            (setq prev-text (plist-get f :text))
            (when cur-reply (setq prev-reply cur-reply))
            (setq idx (1+ idx))))))
    (nreverse out)))

(defun my-agent-shell-review/--build-prompt (numbered-items)
  "Build submission prompt for NUMBERED-ITEMS = ((BATCH-NUM . CARD) ...)."
  (let ((body my-agent-shell-review/--instructions))
    (dolist (entry numbered-items body)
      (let* ((num (car entry))
             (it (cdr entry))
             (qlines (seq-remove (lambda (s) (string-blank-p s))
                                 (split-string (or (plist-get it :quote) "") "\n")))
             (quoted (mapconcat (lambda (l) (concat "> " l)) qlines "\n")))
        (setq body
              (concat body
                      (format "评论 %d:\n%s原文引用:\n%s\n我的评论: %s\n\n"
                              num
                              (if (plist-get it :context)
                                  (concat "（" (plist-get it :context) "）\n")
                                "")
                              (if (string-empty-p quoted) "(未引用原文)" quoted)
                              (plist-get it :text))))))))

(defun my-agent-shell-review/--parse-replies (md)
  "Parse ===REPLY N=== ... ===END=== blocks in MD into ((N . BODY) ...)."
  (let (out)
    (with-temp-buffer
      (insert md)
      (goto-char (point-min))
      (while (re-search-forward "^===REPLY \\([0-9]+\\)===\\s-*\\(\\(?:.\\|\n\\)*?\\)\\s-*===END===" nil t)
        (push (cons (string-to-number (match-string 1))
                    (string-trim (match-string 2)))
              out)))
    (nreverse out)))

(defun my-agent-shell-review/--update-nth (n list fn)
  "Return a copy of LIST with element N replaced by (funcall FN element)."
  (let ((i 0))
    (mapcar (lambda (x)
              (prog1 (if (= i n) (funcall fn x) x)
                (setq i (1+ i))))
            list)))

(defun my-agent-shell-review/--update-one-card-turn (c fidx body)
  "Return updated copy of card C with BODY attached to turn FIDX (nil=original)."
  (let ((nc (copy-sequence c)))
    (cond ((null fidx)
           (plist-put nc :replies (append (plist-get nc :replies) (list body)))
           nc)
          ((< fidx (length (plist-get nc :followups)))
           (let ((nf (copy-sequence (nth fidx (plist-get nc :followups)))))
             (plist-put nf :replies (append (plist-get nf :replies) (list body)))
             (plist-put nc :followups
                        (my-agent-shell-review/--update-nth fidx (plist-get nc :followups)
                                                (lambda (_) nf)))
             nc))
          (t nil))))

(defun my-agent-shell-review/--apply-turn-replies (updates)
  "Apply UPDATES = (((CARD-ID . FIDX) . BODY) ...) onto cards buffer-local list."
  (let ((applied 0))
    (dolist (u updates)
      (let ((cid (car (car u)))
            (fidx (cdr (car u)))
            (body (cdr u))
            (done nil))
        (setq my-agent-shell-review/--cards
              (mapcar (lambda (c)
                        (if (= (plist-get c :id) cid)
                            (let ((nc (my-agent-shell-review/--update-one-card-turn c fidx body)))
                              (if nc (progn (setq done t) nc) c))
                          c))
                      my-agent-shell-review/--cards))
        (when done (setq applied (1+ applied)))))
    applied))

(defun my-agent-shell-review/--handle-job (job)
  "Process finished shell output for JOB, attaching replies to card turns."
  (let* ((rbuf (plist-get job :review-buf))
         (start (plist-get job :start-pos))
         (id-map (plist-get job :id-map)))
    (when (buffer-live-p rbuf)
      (let ((md (or (my-agent-shell-review/--extract-message-markdown (min start (point-max)) (point-max))
                    (agent-shell--buffer-markdown-substring
                     (min start (point-max)) (point-max))))
            (updates '()))
        (dolist (pair (my-agent-shell-review/--parse-replies md))
          (let ((hit (assq (car pair) id-map)))
            (when hit
              (push (cons (cdr hit) (cdr pair)) updates))))
        (with-current-buffer rbuf
          (setq updates (my-agent-shell-review/--apply-turn-replies (nreverse updates)))
          (when (> updates 0)
            (my-agent-shell-review/--save-cards)
            (my-agent-shell-review/--render-cards)))
        (my-agent-shell-review/--close-other-windows rbuf)
        (display-buffer rbuf)
        (if (> updates 0)
            (message "已回填 %d/%d 轮回复（底稿文本未改动）" updates (length id-map))
          (message "未解析到匹配的回复分隔块，请到 chat 查看原始输出"))))))

(defun my-agent-shell-review/--shell-finish-hook ()
  "Run in agent-shell after output finishes to deliver pending review jobs."
  (let ((jobs my-agent-shell-review/--jobs))
    (setq my-agent-shell-review/--jobs nil)
    (remove-hook 'shell-maker-finish-output-hook #'my-agent-shell-review/--shell-finish-hook t)
    (dolist (job jobs)
      (condition-case err
          (my-agent-shell-review/--handle-job job)
        (error (message "my-agent-shell-review 回填出错: %S" err))))))

(defun my-agent-shell-review/submit ()
  "Submit all unanswered cards as one batch (numbered 1..K per batch).
Replies are attached to the matching cards once the turn finishes."
  (interactive)
  (let* ((review-buf (current-buffer))
         (pending (my-agent-shell-review/--pending-items))
         (shell (my-agent-shell-review/--find-shell my-agent-shell-review/--shell-buffer)))
    (unless pending
      (user-error "没有待提交的评论（先按 c 添加卡片或按 a 追加追问）"))
    (let* ((numbered '())
           (n 0))
      (dolist (it pending)
        (setq n (1+ n))
        (push (cons n it) numbered))
      (setq numbered (nreverse numbered))
      (let* ((body (my-agent-shell-review/--build-prompt numbered))
             (id-map (mapcar (lambda (entry)
                               (cons (car entry) (plist-get (cdr entry) :key)))
                             numbered))
             (process (with-current-buffer shell (get-buffer-process shell)))
             (start-pos (with-current-buffer shell (marker-position (process-mark process)))))
        (agent-shell-insert :text body :submit t :no-focus t :shell-buffer shell)
        (with-current-buffer shell
          (setq my-agent-shell-review/--jobs
                (append my-agent-shell-review/--jobs
                        (list (list :review-buf review-buf
                                    :start-pos start-pos
                                    :id-map id-map))))
          (add-hook 'shell-maker-finish-output-hook
                    #'my-agent-shell-review/--shell-finish-hook nil t))
        (let ((cids (delete-dups
                     (mapcar (lambda (it) (car (plist-get it :key))) pending))))
          (with-current-buffer review-buf
            (my-agent-shell-review/--apply-submit-folds cids)))
        (message "已提交 %d 条评论（本批已展开，旧批次已折叠），等待回复…" (length pending))))))

(global-set-key (kbd "C-c r o") #'my-agent-shell-review/open)
(global-set-key (kbd "C-c r l") #'my-agent-shell-review/open-recent)

(provide 'my-agent-shell-review)
;;; my-agent-shell-review.el ends here
