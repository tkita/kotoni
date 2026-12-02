;;; kotoni-ui.el --- UI & Interactive Command Layer for Kotoni -*- lexical-binding: t; coding: utf-8; -*-

;; Copyright (C) 2026
;; Version: 0.2
;; Author: Tsuyoshi Kitamoto <tsuyohi.kitamoto@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; 第1階層：Emacsのキーバインド・バッファ表示・オーバーレイ・ウィンドウ描画を担当する最上位モジュール。
;; ktn辞書（Trie-JSON）の高速な補完・変換結果をインタラクティブに表示・制御する。

;;; Code:

(require 'cl-lib)
(require 'ccc)             ; buffer local cursor color control library
(require 'kotoni-data)
(require 'kotoni-fsm)

;;;
;;; 定数・変数・フェイス定義
;;;

(defface ktn-headword-face
  '((t (:inherit underline)))
  "Face for ▽/▼ headword overlay."
  :group 'kotoni)

(defface ktn-selected-face
  '((t (:inherit highlight)))
  "Face for currently selected candidate."
  :group 'kotoni)

(defface ktn-completion-preview-face
  '((t (:foreground "#777777")))
  "Face for dynamic completion preview."
  :group 'kotoni)

(defface ktn-completion-base-face
  '((t (:inherit default)))
  "Face for typed prefix part."
  :group 'kotoni)

(defface ktn-completion-rest-face
  '((t (:inherit font-lock-keyword-face :weight bold)))
  "Face for remaining part."
  :group 'kotoni)

(defface ktn-index-face
  '((t (:background "white" :foreground "black" :underline t)))
  "Face for candidate index keys."
  :group 'kotoni)

(defcustom ktn-indicator " [▼]"
  "Modeline indicator when `ktn-mode` is active."
  :type 'string
  :group 'kotoni)

(defcustom ktn-kakutei-hook nil
  "Hook run when a headword or conversion result is committed (kakutei).
Each function is called with one argument: BASE-TEXT."
  :type 'hook
  :group 'kotoni)

(defcustom ktn-show-candidates-nth-henkan 3
  "何回目の SPC 打鍵で候補一覧を表示するか"
  :type 'integer
  :group 'kotoni)

(defcustom ktn-newline-on-enter t
  "非nilの場合、変換確定時の RET キー打鍵による改行を抑制する。"
  :type 'boolean
  :group 'kotoni)

(defcustom ktn-candidate-style 'child
  "候補表示スタイル。
`nil': 従来版。*ktn-candidates* を開く
`child': child frame 版"
  :type '(choice
          (const :tag "従来版" nil)
          (const :tag "child frame 版" child))
  :group 'kotoni)

(defcustom ktn-enable-live-conversion nil
  "非nilの場合、▽モードで SPC 打鍵前に漢字候補を表示する。"
  :type 'boolean
  :group 'kotoni)

(defvar ktn-select-keys '(?1 ?2 ?3 ?4 ?5 ?6 ?7))

(defvar ktn-lighter "")

(defconst ktn-candidate-buffer-name " *ktn-candidates*")

(defvar ktn--candidate-child-frame nil
  "Frame used for the candidate popup child window.")

;;;
;;; State helpers
;;;

(defun ktn--headword-current ()
  "現在の見出し語オブジェクトを返す。未設定なら nil。"
  (when (boundp 'ktn--current-headword)
    ktn--current-headword))

(defun ktn--headword-mode-p (&rest modes)
  "現在の見出し語の mode が MODES のいずれかなら t。"
  (let ((hw (ktn--headword-current)))
    (and hw
         (memq (ktn-headword-mode hw) modes))))

(defun ktn--active-headword-p ()
  "見出し語入力中または変換中なら t。"
  (or (ktn--headword-mode-p 'headword)
      (ktn--headword-mode-p 'converting)))

(defun ktn--current-input-string (&optional hw)
  "現在の入力文字列を返す。"
  (let* ((hw (or hw (ktn--headword-current)))
         (okuri-first (and hw (ktn-headword-okuri-roma-first hw))))
    (when hw
      (concat (ktn-headword-buffer hw)
              (ktn-headword-roma-buffer hw)
              (unless (string-empty-p okuri-first)
                "*")
              (ktn-headword-okuri-buffer hw)
              (ktn-headword-okuri-roma-buffer hw)))))


;;;
;;; カーソル・バッファ・ウィンドウ管理の共通ヘルパー
;;;

(defun ktn--set-cursor-red ()
  "Set the current buffer's cursor color to red via ccc.el."
  (when (fboundp #'ccc-set-buffer-local-cursor-color)
    (ccc-set-buffer-local-cursor-color "red")))

(defun ktn--unset-cursor-red ()
  "Restore the normal cursor color for the current buffer via ccc.el."
  (when (fboundp #'ccc-set-cursor-color-buffer-local)
    (ccc-set-cursor-color-buffer-local nil)))

(defun ktn--get-or-create-candidate-buffer ()
  (get-buffer-create ktn-candidate-buffer-name))

(defun ktn--close-candidate-window ()
  (when-let* ((buf (get-buffer ktn-candidate-buffer-name)))
    (delete-windows-on buf)))

(defun ktn--cleanup-headword ()
  (when-let* ((hw (ktn--headword-current)))
    (when (overlayp (ktn-headword-headword-overlay hw))
      (delete-overlay (ktn-headword-headword-overlay hw))
      (setf (ktn-headword-headword-overlay hw) nil))
    (when (markerp (ktn-headword-start-marker hw))
      (setf (ktn-headword-start-marker hw) nil)))
  (ktn--close-candidate-window)
  (ktn--close-candidate-window-dispatch)
  (setq ktn--normal-roma-buffer "")
  (ktn--state-reset))

;;;
;;; 見出し語の表示制御
;;;

(defun ktn--render-inline-content ()
  "▽モードおよび▼モードにおける表示内容を構築し、オーバーレイに適用する。"
  (let ((hw (ktn--headword-current)))
    (cond
     ;; --- ▽ 見出し語入力モード ---
     ((ktn--headword-mode-p 'headword)
      (let* ((input-str (ktn--current-input-string hw))
             (display-headword (concat "▽" input-str))
             (_ (unless (> (ktn-headword-completion-tab-count hw) 0)
                  (ktn--ensure-completion-cands hw input-str)))
             (preview-suffix (if ktn-enable-live-conversion
                                 "" ; live-conversionなときは、見出し語補完は非表示
                               (ktn--get-current-completion-suffix))))

        (overlay-put (ktn-headword-headword-overlay hw) 'before-string
                     (propertize display-headword 'face 'ktn-headword-face))
        (overlay-put (ktn-headword-headword-overlay hw) 'after-string
                     (if (and preview-suffix
                              (not (string-empty-p preview-suffix)))
                         (propertize preview-suffix 'face 'ktn-completion-preview-face 'cursor t)))))

     ;; --- ▼ 変換モード ---
     ((ktn--headword-mode-p 'converting)
      (let* ((cand (nth (ktn-headword-candidate-index hw) (ktn-headword-candidates hw)))
             (cand-str (cond ((stringp cand) cand)
                             ((consp cand) (or (car cand) (format "%s" cand)))
                             ((listp cand) (format "%s" (car cand)))
                             (t (format "%s" cand))))
             (display-str (concat "▼" cand-str)))
        (overlay-put (ktn-headword-headword-overlay hw) 'before-string
                     (propertize display-str 'face 'ktn-headword-face))
        (overlay-put (ktn-headword-headword-overlay hw) 'after-string nil))))))

(defun ktn--manage-headword-overlay ()
  "現在のモードに応じてインラインオーバーレイの生成・削除・位置調整を行う。"
  (let ((hw (ktn--headword-current)))
    (if (not (ktn--active-headword-p))
        ;; 非アクティブ時はオーバーレイを削除
        (when (and hw
                   (overlayp (ktn-headword-headword-overlay hw)))
          (delete-overlay (ktn-headword-headword-overlay hw))
          (setf (ktn-headword-headword-overlay hw) nil))

    ;; アクティブ時はオーバーレイを現在位置に確保して追従させる
    (unless (and hw
                 (overlayp (ktn-headword-headword-overlay hw))
                 (overlay-buffer (ktn-headword-headword-overlay hw)))
      (let ((pos (point)))
        (setf (ktn-headword-headword-overlay hw) (make-overlay pos pos nil t t))))
    (move-overlay (ktn-headword-headword-overlay hw) (point) (point)))))

(defun ktn--update-inline-display ()
  "インライン表示の更新を行うメイン関数。"
  (ktn--manage-headword-overlay)
  (when (ktn--active-headword-p)
    (ktn--render-inline-content)
    (and (null noninteractive)
         (ktn--headword-mode-p 'headword)
         ktn-enable-live-conversion
         (ktn--show-live-conversion-child))))

(defun ktn--show-live-conversion ()
  ;; ▽モードにおける見出し語入力中
  ;;   いま入力中のひらがな文字列をキーとして漢字候補を表示する
  (let* ((hw        (ktn--headword-current))
         (input-str (and hw
                         (ktn--current-input-string hw))))
    (if (or (not input-str)
            (string-empty-p input-str))
        (message "")

      ;; 辞書から候補を検索
      (let ((cands (ktn-search-jisyo-combined input-str)))
        (if (null cands)
            (message "候補なし: %s" input-str)

          ;; 候補をリストアップ（例: 最大10件）
          (let* ((display-cands (cl-subseq cands 0 (min 10 (length cands))))
                 (c-strs        (mapcar (lambda (c)
                                          (if (consp c)
                                              (car c)
                                            c))
                                        display-cands))
                 ;; 改行区切りで連結して message 表示
                 (msg-content (string-join c-strs "\n")))
            (message "--- ライブ変換候補 (%s) ---\n%s" input-str msg-content)))))))

(defun ktn--show-live-conversion-child ()
  "▽モードにおける見出し語入力中、入力中の文字列に対する辞書候補の上位数件を child frame に表示する。"
  (let* ((hw        (ktn--headword-current))
         (input-str (and hw
                         (ktn--current-input-string hw))))
    (if (or (not input-str)
            (string-empty-p input-str))
        (ktn--close-candidate-window-child)

      (let* ((cands         (ktn--lookup-candidates input-str))
             (limited-cands (and cands
                                 (cl-subseq cands 0 (min 5 (length cands)))))
             (lines         (mapcar (lambda (c)
                                      (let* ((word  (nth 0 c))
                                             (annot (nth 1 c)))
                                        (if (and annot (not (string-empty-p annot)))
                                            (format " %s;%s" word annot)
                                          (format " %s" word))))
                                    limited-cands)))
        (if (null lines)
            (ktn--close-candidate-window-child)
          (let* ((content  (string-join lines "\n"))
                 (buf      (ktn--get-or-create-candidate-buffer))
                 (frame    (ktn--ensure-candidate-child-frame))
                 (root-win (frame-root-window frame))
                 (height   (max 1 (min 5 (length lines)))))
            (with-current-buffer buf
              (let ((inhibit-read-only t))
                (setq-local mode-line-format   nil
                            header-line-format nil
                            cursor-type        nil
                            truncate-lines     t
                            word-wrap          nil
                            scroll-margin      0)
                (erase-buffer)
                (insert content)))
            (set-frame-parameter frame 'alpha '(70 70))
            (set-window-fringes root-win 0 0 nil t)
            (set-window-buffer  root-win buf)

            (ktn--position-candidate-child-frame frame)
            (set-frame-size frame
                            (max 20 (min 40 (frame-width (selected-frame))))
                            height)
            (make-frame-visible frame)))))))


;;;
;;; 候補ウィンドウの描画と位置制御
;;;

(defun ktn--render-candidate-window (parts total current-page)
  "候補ウィンドウの共通描画・レイアウト・ページャー生成処理。"
  (let* ((buf                  (ktn--get-or-create-candidate-buffer))
         (win                  (display-buffer buf))
         (win-width            (if (window-live-p win)
                                   (window-width win)
                                 (frame-width)))
         (page-size            (length ktn-select-keys))
         (total-pages          (ceiling total (float page-size)))
         (page-str             (mapconcat (lambda (i)
                                            (if (= i current-page) "■" "□"))
                                          (number-sequence 0 (1- total-pages))
                                          ""))
         (max-avail-width      (- win-width 4))
         (display-page-str     (if (> (string-width page-str) max-avail-width)
                                   (format "(%d/%d)" (1+ current-page) total-pages)
                                 page-str))
         (padding              (max 0 (- win-width (string-width display-page-str) 2)))
         (right-aligned-page   (concat (make-string padding ?\s) display-page-str))
         (content              (concat (mapconcat #'identity (nreverse parts) "\n")
                                       (if (> total page-size)
                                           (concat "\n" right-aligned-page)
                                         ""))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert content)))
    (when (window-live-p win)
      (with-selected-window win
        (fit-window-to-buffer win)))))

(defun ktn--normalize-candidate-cell (cand)
  "候補を `(word annotation source)` 形式に正規化する。"
  (cond
   ;; 既に期待形式
   ((and (listp cand) (>= (length cand) 3))
    (list (nth 0 cand) (nth 1 cand) (nth 2 cand)))

   ;; "word;annotation" 形式
   ((stringp cand)
    (let* ((parsed (ktn--split-stat-candidate cand))
           (word  (car parsed))
           (annot (cdr parsed)))
      (list word annot 'user)))

   ;; cons 形式
   ((consp cand)
    (list (car cand) nil 'system))

   ;; それ以外
   (t
    (list (format "%s" cand) nil 'system))))

(defun ktn--show-candidates-window ()
  "変換候補ウィンドウを表示する。"
  (if (not (ktn--headword-mode-p 'converting))
      (ktn--close-candidate-window)
    (let* ((hw           (ktn--headword-current))
           (candidates   (ktn-headword-candidates hw))
           (total        (length candidates))
           (page-size    (length ktn-select-keys))
           (current-idx  (ktn-headword-candidate-index hw))
           (current-page (/ current-idx page-size))
           (start        (* current-page page-size))
           (end          (min total (+ start page-size)))
           parts)
      (when candidates
        (cl-loop for i from start below end
                 for cand-cell = (ktn--normalize-candidate-cell (nth i candidates))
                 for c-str = (nth 0 cand-cell)
                 for annot = (nth 1 cand-cell)
                 for source = (nth 2 cand-cell)
                 for source-marker = (if (eq source 'user) "+" " ")
                 for display-str = (if (and annot
                                            (not (string-empty-p annot)))
                                       (concat c-str ";" annot)
                                     c-str)
                 for key-char = (nth (- i start) ktn-select-keys)
                 for key-str = (propertize (format " %c " key-char) 'face 'ktn-index-face)
                 for formatted = (concat source-marker " " key-str " " display-str)
                 do (push (if (= i current-idx)
                              (propertize formatted 'face 'ktn-selected-face)
                            formatted) parts))
        (ktn--render-candidate-window-dispatch parts total current-page)))))

(defun ktn-previous-candidate ()
  "Move to the previous conversion candidate."
  (interactive)
  (when (ktn--headword-mode-p 'converting)
    (let* ((hw    (ktn--headword-current))
           (total (length (ktn-headword-candidates hw)))
           (idx   (ktn-headword-candidate-index hw)))
      (when (> total 0)
        (setf (ktn-headword-candidate-index hw) (mod (1- idx) total))
        (ktn--update-inline-display)
        (ktn--show-candidates-window)))))

(defun ktn-next-candidate ()
  "Move to the next conversion candidate."
  (interactive)
  (when (ktn--headword-mode-p 'converting)
    (let* ((hw    (ktn--headword-current))
           (total (length (ktn-headword-candidates hw)))
           (idx   (ktn-headword-candidate-index hw)))
      (when (> total 0)
        (setf (ktn-headword-candidate-index hw) (mod (1+ idx) total))
        (ktn--update-inline-display)
        (ktn--show-candidates-window)))))

(defun ktn-next-page ()
  "Move to the next page of candidates."
  (interactive)
  (when (ktn--headword-mode-p 'converting)
    (let* ((hw        (ktn--headword-current))
           (total     (length (ktn-headword-candidates hw)))
           (page-size (length ktn-select-keys))
           (idx       (ktn-headword-candidate-index hw))
           (new-idx   (min (1- total) (+ idx page-size))))
      (setf (ktn-headword-candidate-index hw) new-idx)
      (ktn--update-inline-display)
      (ktn--show-candidates-window))))

(defun ktn-prior-page ()
  "Move to the previous page of candidates."
  (interactive)
  (when (ktn--headword-mode-p 'converting)
    (let* ((hw (ktn--headword-current))
           (page-size (length ktn-select-keys))
           (idx (ktn-headword-candidate-index hw))
           (new-idx (max 0 (- idx page-size))))
      (setf (ktn-headword-candidate-index hw) new-idx)
      (ktn--update-inline-display)
      (ktn--show-candidates-window))))

;;;
;;; 候補ウィンドウの別実装/フレーム制御
;;;

(defconst ktn--candidate-style-table
  '((nil   . (ktn--render-candidate-window       . ktn--close-candidate-window))
    (child . (ktn--render-candidate-window-child . ktn--close-candidate-window-child))))

(defun ktn--candidate-style-entry ()
  (or (assoc ktn-candidate-style ktn--candidate-style-table)
      (assoc nil                 ktn--candidate-style-table)))

(defun ktn--render-candidate-window-dispatch (parts total current-page)
  (let ((render-fn (car (cdr (ktn--candidate-style-entry)))))
    (funcall render-fn parts total current-page)))

(defun ktn--close-candidate-window-dispatch ()
  (let ((close-fn (cdr (cdr (ktn--candidate-style-entry)))))
    (funcall close-fn)))

(defun ktn--close-candidate-window-child ()
  (when (and (boundp 'ktn--candidate-child-frame)
             (frame-live-p ktn--candidate-child-frame))
    (delete-frame ktn--candidate-child-frame)
    (setq ktn--candidate-child-frame nil)))

(defun ktn--setup-candidate-frame (frame)
  (dolist (spec
           '((undecorated           . t)
             (title                 . "")
             (border-color          . "#b8a04f")
             (internal-border-width . 2)
             (background-color      . "#fff3b0")
             (foreground-color      . "#222222")
             ;; (alpha                 . (90 90)))
           ))
    (set-frame-parameter frame (car spec) (cdr spec)))
  (when (frame-live-p frame)
    (let ((win (frame-root-window frame)))
      (set-window-fringes win 0 0))))

(defun ktn--ensure-candidate-child-frame ()
  "候補表示用 child frame を作成または再利用する。"
  (unless (and (frame-live-p ktn--candidate-child-frame)
               (frame-parameter ktn--candidate-child-frame 'parent-frame))
    (setq ktn--candidate-child-frame (make-frame
                                      `((name                   . "")
                                        (title                  . "")
                                        (undecorated            . t)
                                        (minibuffer             . nil)
                                        (parent-frame           . ,(selected-frame))
                                        (internal-border-width  . 2)
                                        (border-width           . 0)
                                        (vertical-scroll-bars   . nil)
                                        (horizontal-scroll-bars . nil)
                                        (menu-bar-lines         . 0)
                                        (tool-bar-lines         . 0)
                                        (unsplittable           . t)
                                        (no-accept-focus        . t)
                                        (visibility             . nil)
                                        (cursor-type            . nil))))
    (ktn--setup-candidate-frame          ktn--candidate-child-frame)
    (ktn--position-candidate-child-frame ktn--candidate-child-frame))

  ktn--candidate-child-frame)

;; (defun ktn--position-candidate-child-frame (frame)
;;   (let* ((posn (posn-at-point (point)))
;;          (xy   (and posn (posn-x-y posn))))
;;     (if xy
;;         (set-frame-position frame
;;                             (+ (car xy) 16)
;;                             (+ (cdr xy) 20))
;;       ;; フォールバック
;;       (set-frame-position frame 40 40))))

(defun ktn--position-candidate-child-frame (frame)
  (let* ((posn      (posn-at-point (point)))
         (win       (and posn (posn-window posn)))
         (xy        (and posn (posn-x-y posn)))
         (mb        (active-minibuffer-window))
         (mb-edges  (and mb (window-pixel-edges mb)))
         (mb-left   (and mb-edges (nth 0 mb-edges)))
         (mb-top    (and mb-edges (nth 1 mb-edges)))
         (win-edges (and win (window-pixel-edges win)))
         (win-left  (and win-edges (nth 0 win-edges)))
         (win-top   (and win-edges (nth 1 win-edges))))
    (cond
     ;; minibuffer にいるときは、その上に出す
     ((and mb-edges win (window-minibuffer-p win))
      (let* ((x (+ (or mb-left 0) (or (car xy) 0) 16))
             (y (- (or mb-top 0) (frame-pixel-height frame) 8)))
        (set-frame-position frame x y)))

     ;; 通常の window 内
     ((and win-edges xy)
      (set-frame-position frame
                          (+ (or win-left 0) (car xy) 16)
                          (+ (or win-top 0) (cdr xy) 20)))

     (t
      (set-frame-position frame 40 40)))))

(defun ktn--render-candidate-window-child (parts total current-page)
  (let* ((buf        (ktn--get-or-create-candidate-buffer))
         (frame      (ktn--ensure-candidate-child-frame))
         (page-size  (length ktn-select-keys))
         (page-total (max 1 (ceiling total page-size)))
         (page-label (format "Page %d/%d" (1+ current-page) page-total))
         (content-lines (append (mapcar (lambda (s)
                                          (string-trim-right s "\n"))
                                        (nreverse parts))
                                (list page-label)))
         (content    (string-trim-right
                      (mapconcat #'identity content-lines "\n")
                      "\n")))

    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (setq-local mode-line-format   nil
                    header-line-format nil
                    cursor-type        nil
                    truncate-lines     t
                    word-wrap          nil
                    scroll-margin      0)
        (erase-buffer)
        (insert content)))

    (let ((root-win (frame-root-window frame)))
      (set-window-fringes root-win 0 0 nil t)
      (set-frame-parameter frame 'alpha '(90 90))
      (set-window-buffer  root-win buf))

    (with-selected-frame frame
      (let* (
             ;; (line-count (max 1 (with-current-buffer buf
             ;;                      (count-lines (point-min) (point-max)))))
             (line-count (with-current-buffer buf
                           (save-excursion
                             (goto-char (point-max))
                             (line-number-at-pos (point) t))))

             (height     (max 3 (min 20 line-count))))
        (set-frame-size frame (max 20 (min 40 (frame-width (selected-frame)))) height)
        (make-frame-visible frame)))

    frame))

;;;
;;; 補完候補の生成と補完ウィンドウ
;;;

(defun ktn--format-completion-candidate (candidate base-string)
  "CANDIDATE のうち BASE-STRING に一致する部分を `ktn-completion-base-face` で、
残りの部分を `ktn-completion-rest-face` で装飾して返す。"
  (let* ((base (or base-string ""))
         (base-len (length base)))
    (if (and (> base-len 0)
             (<= base-len (length candidate))
             (string-prefix-p base candidate))
        (concat
         (propertize (substring candidate 0 base-len) 'face 'ktn-completion-base-face)
         (propertize (substring candidate base-len)   'face 'ktn-completion-rest-face))
      (propertize candidate 'face 'ktn-completion-rest-face))))

(defun ktn--show-completion-window ()
  "見出し語の TAB 補完候補ウィンドウを表示する。"
  (let* ((hw       (ktn--headword-current))
         (cands    (and hw (ktn-headword-completion-cands hw)))
         (base-str (and hw (ktn-headword-completion-base hw))))
    (if (not cands)
        (ktn--close-candidate-window)
      (let* ((total        (length cands))
             (page-size    (length ktn-select-keys))
             (current-idx  (ktn-headword-completion-index hw))
             (current-page (/ current-idx page-size))
             (start        (* current-page page-size))
             (end          (min total (+ start page-size)))
             parts)
        (cl-loop for i from start below end
                 for cand = (nth i cands)
                 for key-char = (nth (- i start) ktn-select-keys)
                 for key-str = (propertize (format " %c " key-char) 'face 'ktn-index-face)
                 for formatted-cand = (ktn--format-completion-candidate cand base-str)
                 for formatted = (concat "    " key-str " " formatted-cand)
                 do (push (if (= i current-idx)
                              (propertize formatted 'face 'ktn-selected-face)
                            formatted)
                          parts))
        (ktn--render-candidate-window parts total current-page)))))

(defun ktn--get-current-completion-suffix ()
  (when-let* ((hw (ktn--headword-current))
              (current-input (ktn--current-input-string hw))
              ((ktn--headword-mode-p 'headword))
              ((string-empty-p (ktn-headword-okuri-roma-first hw)))
              ((not (string-empty-p current-input))))
    (unless (> (ktn-headword-completion-tab-count hw) 0)
      (ktn--ensure-completion-cands hw current-input))
    (when-let* ((cands (ktn-headword-completion-cands hw))
                (first-cand (nth (ktn-headword-completion-index hw) cands))
                ((string-prefix-p current-input first-cand)))
      (substring first-cand (length current-input)))))

(defun ktn--ensure-completion-cands (hw current-input)
  "CURRENT-INPUT に対する補完候補をロード・維持する。"
  (let ((base  (ktn-headword-completion-base hw))
        (cands (ktn-headword-completion-cands hw)))
    (cond
     ((string-empty-p current-input)
      (setf (ktn-headword-completion-base hw) nil
            (ktn-headword-completion-cands hw) nil
            (ktn-headword-completion-index hw) 0))

     ((and base cands (string-prefix-p base current-input))
      (let ((filtered (cl-remove-if-not
                       (lambda (cand) (string-prefix-p current-input cand))
                       cands)))
        (setf (ktn-headword-completion-base hw) current-input
              (ktn-headword-completion-cands hw) filtered
              (ktn-headword-completion-index hw) 0)))

     ((or (null base)
          (null cands)
          (not (string-prefix-p base current-input)))
      (setf (ktn-headword-completion-base hw) current-input
            (ktn-headword-completion-index hw) 0
            (ktn-headword-completion-cands hw) (ktn--complete-search-headword current-input))))))

(defun ktn--headword-completion (&optional delta)
  "見出し語入力中の補完処理。"
  (interactive)
  (let ((d (or delta 1)))
    ;; いま入力中の見出し語が辞書に存在すれば（送り仮名が未入力のときだけ）
    (when-let* ((hw (ktn--headword-current)))
      (when (string-empty-p (ktn-headword-okuri-roma-first hw))
        (let* ((raw-input (ktn--current-input-string hw)))
          (unless (ktn-headword-completion-base hw)
            (setf (ktn-headword-completion-base hw) raw-input
                  (ktn-headword-completion-cands hw) (ktn--complete-search-headword raw-input)
                  (ktn-headword-completion-index hw) 0))

          (let ((cands (ktn-headword-completion-cands hw)))
            (when (and cands (> (length cands) 0))
              (let* ((total     (length cands))
                     (tab-count (ktn-headword-completion-tab-count hw))
                     (idx       (ktn-headword-completion-index hw))
                     (new-idx (if (and (= tab-count 0)
                                       (= d 1))
                                  idx
                                (mod (+ idx d) total)))
                     (chosen (nth new-idx cands)))
                (setf (ktn-headword-completion-tab-count hw) (1+ tab-count)
                      (ktn-headword-completion-index hw) new-idx
                      (ktn-headword-buffer hw) chosen
                      (ktn-headword-roma-buffer hw) "")
                (ktn--update-inline-display)
                (when (> (ktn-headword-completion-tab-count hw) 1)
                  (ktn--close-candidate-window-child)
                  (ktn--show-completion-window))))))))))


;;;
;;; キー入力の正規化とディスパッチ
;;;

(defconst ktn-dispatch-table
  '((( C-g  7                     ) . ktn-quit)
    (( C-h  8                     ) . ktn-backspace-handler)
    (( C-j 10                     ) . ktn-kakutei)
    (( C-m 13 RET return [return] ) . ktn-return-key-handler)
    (( SPC 32                     ) . ktn-start-henkan)
    (( M-SPC                      ) . ktn-completion-and-henkan) ; ktn--normalize-input() で正規化
    (( TAB tab [tab] ?\t          ) . ktn-tab-key-handler)
    (( <backtab> backtab S-TAB    ) . ktn-backtab-key-handler)
    (( <prior>   prior            ) . ktn-prior-page) ; PgUp
    (( <next>    next             ) . ktn-next-page)) ; PgDn
  "キーイベントに割り当てる関数。ktn-handle-input() で使用。")

(defun ktn--normalize-input (ch keys)
  "入力イベント CH とキーシーケンス KEYS を前裁きし、抽象化されたキーを返す。"
  (let ((key-desc (and keys (key-description keys))))
    (cond
     ;; --- M-SPC / ESC SPC の揺らぎをすべて 'M-SPC に正規化 ---
     ((or (and key-desc (or (equal key-desc "M-SPC")
                            (equal key-desc "ESC SPC")
                            (string-prefix-p "ESC" key-desc)))
          (and (numberp ch) (= ch 32) keys (seq-contains-p keys 27))
          (and (integerp ch) (= (logand ch #x3fff) 32) (not (= ch 32)))
          (equal ch 134217760)) ; テスト等で渡る特定の値
      'M-SPC)
     
     ;; --- 通常の数値やシンボルはそのまま返す ---
     (t ch))))

(defun ktn--lookup-dispatch (ch &optional keys)
  "前裁きされたキーを基に `ktn-dispatch-table' を検索する（本体）。"
  (let ((norm-key (ktn--normalize-input ch keys)))
    (cl-find-if
     (lambda (entry)
       (let ((table-keys (car entry)))
         (cl-some
          (lambda (k)
            (cond
             ;; 1. 数値同士の比較
             ((and (numberp k) (numberp norm-key) (= k norm-key))     t)
             ;; 2. シンボルやその他の完全一致 (equal)
             ((equal k norm-key)                                      t)
             ;; 3. キーシーケンス（keys）との比較
             ((and keys (equal k keys))                               t)
             ;; 4. キーディスクリプション文字列の一致
             ((and keys (stringp k) (equal k (key-description keys))) t)
             (t nil)))
          (if (listp table-keys) table-keys (list table-keys)))))
     ktn-dispatch-table)))

(defun ktn-handle-input ()
  "静的ディスパッチテーブルを活用した FSM 中央ディスパッチャ。"
  (interactive)
  (barf-if-buffer-read-only)
  (let* ((ch      last-command-event)
         (keys    (this-command-keys)) ; 実際に押されたキーのシーケンス（文字列またはベクタ）を取得
         (matched (ktn--lookup-dispatch ch keys)))
    (cond
     (matched                            (call-interactively (cdr matched)))
     ((ktn--headword-mode-p 'headword)   (ktn--handle-headword-mode ch #'ktn-start-henkan) (ktn--update-inline-display))
     ((ktn--headword-mode-p 'converting) (ktn--handle-converting-mode ch)                  (ktn--update-inline-display))

     (t
      (ktn--handle-normal-mode ch)
      (when (ktn--headword-mode-p 'headword)
        (ktn--update-inline-display))))))


;;;
;;; 変換開始・確定・終了
;;;

(defun ktn--prompt-dict-registration ()
  (let* ((hw (ktn--headword-current))
         (enable-recursive-minibuffers t)
         (midasi (if (not (string-empty-p (ktn-headword-okuri-roma-first hw)))
                     (concat (ktn-headword-buffer hw) (ktn-headword-okuri-roma-first hw))
                   (ktn-headword-buffer hw)))
         (display-label (concat (ktn-headword-buffer hw) (ktn-headword-okuri-buffer hw)))
         (user-word (minibuffer-with-setup-hook
                        #'(lambda ()
                            (local-set-key (kbd "C-g") #'abort-recursive-edit)
                            (local-set-key (kbd "C-c C-c") #'(lambda ()
                                                               (interactive)
                                                               (when (active-minibuffer-window)
                                                                 (exit-minibuffer)))))
                      (read-from-minibuffer (format "[辞書登録] '%s' に対する単語を入力 (完了は C-c C-c): " display-label)))))
    (if (and user-word
             (not (string-empty-p user-word)))
        (let ((pos (and (markerp (ktn-headword-start-marker hw))
                        (marker-position (ktn-headword-start-marker hw)))))
          (ktn--register-word midasi user-word)
          (ktn--cleanup-headword)
          (when pos
            (goto-char pos)
            (insert user-word))
          (message "新しい単語を辞書に登録しました: [%s] -> %s" midasi user-word))
      (ktn-quit))))

(defun ktn-completion-and-henkan ()
  (interactive)
  (ktn--headword-completion 1)
  (call-interactively #'ktn-start-henkan))

(defun ktn-start-henkan ()
  "Start conversion or cycle through candidates with SPC."
  (interactive)
  (cond
   ;;
   ((ktn--headword-mode-p 'headword)
    (let ((hw (ktn--headword-current)))
      ;; ローマ字バッファに入力が残っていれば、それを本体バッファに吸収する
      (unless (string-empty-p (ktn-headword-roma-buffer hw))
        (setf (ktn-headword-buffer hw) (concat (ktn-headword-buffer hw) (ktn-headword-roma-buffer hw))
              (ktn-headword-roma-buffer hw) ""))

      ;; 送り仮名のローマ字バッファに入力が残っていれば、それを本体送りバッファへ反映する
      (unless (string-empty-p (ktn-headword-okuri-roma-buffer hw))
        (setf (ktn-headword-okuri-buffer hw) (concat (ktn-headword-okuri-buffer hw) (ktn-headword-okuri-roma-buffer hw))
              (ktn-headword-okuri-roma-buffer hw) ""))

      ;; 「ん」補正: 末尾が "n" のとき "ん" に直す
      (when (string-suffix-p "n" (ktn-headword-buffer hw))
        (setf (ktn-headword-buffer hw) (concat (substring (ktn-headword-buffer hw) 0 -1) "ん")))


      (let ((cands (if (not (string-empty-p (ktn-headword-okuri-roma-first hw)))
                       (ktn-search-jisyo-with-okuri-combined (ktn-headword-buffer hw)
                                                             (ktn-headword-okuri-roma-first hw)
                                                             (ktn-headword-okuri-buffer hw))
                     (if (fboundp 'ktn--search-jisyo)
                         (ktn--search-jisyo (ktn-headword-buffer hw))
                       (ktn-search-jisyo-combined (ktn-headword-buffer hw)))
                     )))
        (if (not cands)
            (ktn--prompt-dict-registration)
          (setf (ktn-headword-henkan-count hw) 0
                (ktn-headword-candidates hw) cands
                (ktn-headword-candidate-index hw) 0
                (ktn-headword-mode hw) 'converting)
          (ktn--update-inline-display)))))
   ;;
   ((ktn--headword-mode-p 'converting)
    (let ((hw (ktn--headword-current)))
      (setf (ktn-headword-henkan-count hw) (1+ (ktn-headword-henkan-count hw)))
      (if (>= (1+ (ktn-headword-candidate-index hw))
              (length (ktn-headword-candidates hw)))
          (ktn--prompt-dict-registration)
        (setf (ktn-headword-candidate-index hw) (1+ (ktn-headword-candidate-index hw)))
        (ktn--update-inline-display)
        (when (>= (ktn-headword-henkan-count hw)
                  (1- ktn-show-candidates-nth-henkan))
          (ktn--show-candidates-window)))))
   ;;
   (t (insert " "))))

(defun ktn-kakutei ()
  "Commit current headword or conversion result and insert into buffer."
  (interactive)
  (when (ktn--headword-current)
    (ktn--kakutei-internal)))

(defun ktn--kakutei-internal ()
  (let* ((hw (ktn--headword-current))
         (midasi (if (not (string-empty-p (ktn-headword-okuri-roma-first hw)))
                     (concat (ktn-headword-buffer hw) (ktn-headword-okuri-roma-first hw))
                   (ktn-headword-buffer hw)))
         (base-text (if (ktn--headword-mode-p 'converting)
                        (car (nth (ktn-headword-candidate-index hw) (ktn-headword-candidates hw)))
                      (concat (ktn-headword-buffer hw)
                              (ktn-headword-roma-buffer hw)
                              (ktn-headword-okuri-buffer hw))))
         (p-proc (ktn-headword-post-processor hw))
         (text (if (functionp p-proc)
                   (funcall p-proc base-text)
                 base-text))
         (pos (and (markerp (ktn-headword-start-marker hw))
                   (marker-position (ktn-headword-start-marker hw)))))

    (ktn--add-recent-history midasi)

    (when (ktn--headword-mode-p 'converting)
      (ktn--record-candidate-stat midasi base-text))

    (setf (ktn-headword-post-processor hw) nil)
    (ktn--cleanup-headword)
    (when pos
      (goto-char pos)
      (insert text))

    (run-hook-with-args 'ktn-kakutei-hook base-text)))

(defun ktn-quit ()
  "Cancel current input sequence or return from converting to headword mode."
  (interactive)
  (cond
   ((ktn--headword-mode-p 'headword)
    (ktn--cleanup-headword))

   ((ktn--headword-mode-p 'converting)
    (let ((hw (ktn--headword-current)))
      (setf (ktn-headword-mode hw) 'headword
            (ktn-headword-candidates hw) nil
            (ktn-headword-candidate-index hw) 0)
      (message "")
      (ktn--close-candidate-window-dispatch)
      (ktn--update-inline-display)))

   (t 
    (keyboard-quit))))

;;;
;;; キーイベントハンドラ
;;;

(defun ktn-return-key-handler ()
  "RET / C-m 打鍵時の処理"
  (interactive)
  (if (not (ktn--headword-current))
      (newline)
    (ktn-kakutei)
    (and ktn-newline-on-enter
         (newline))))

(defun ktn-tab-key-handler ()
  "TAB 打鍵時の処理。"
  (interactive)
  (cond
   ((and (ktn--headword-current)
         (ktn-headword-hassamu-active-p (ktn--headword-current)))
    (when (fboundp #'ktn--hassamu-accept-current)
      (ktn--hassamu-accept-current)))

   ((ktn--headword-mode-p 'headword)
    (ktn--headword-completion 1))

   (t
    (insert "\t"))))

(defun ktn-backtab-key-handler ()
  "Shift-TAB / backtab 打鍵時の処理。"
  (interactive)
  (cond
   ((ktn--headword-mode-p 'converting)
    (ktn-previous-candidate))
   ((ktn--headword-mode-p 'headword)
    (ktn--headword-completion -1))
   (t
    (insert "\t"))))

(defun ktn-backspace-handler ()
  "Delete character backward in headword mode or normal mode."
  (interactive)
  (cond
   ((ktn--headword-mode-p 'converting)
    (ktn-quit))

   ((ktn--headword-mode-p 'headword)
    (let ((hw (ktn--headword-current)))
      (when (or (> (ktn-headword-completion-tab-count hw) 0)
                (get-buffer ktn-candidate-buffer-name))
        (ktn--close-candidate-window)
        (setf (ktn-headword-completion-tab-count hw) 0
              (ktn-headword-completion-index hw) 0))

      (cond
       ((not (string-empty-p (ktn-headword-roma-buffer hw)))
        (let ((roma (ktn-headword-roma-buffer hw)))
          (setf (ktn-headword-roma-buffer hw) (substring roma 0 -1))
          (ktn--update-inline-display)))
       ((not (string-empty-p (ktn-headword-buffer hw)))
        (let ((h (ktn-headword-buffer hw)))
          (setf (ktn-headword-buffer hw) (substring h 0 -1))
          (ktn--update-inline-display))
        (when (string-empty-p (ktn-headword-buffer hw))
          (ktn--cleanup-headword)))
       (t
        (ktn--cleanup-headword)))))
   (t
    (delete-char -1))))


;;;
;;; 初期化
;;;

(defvar ktn--setup-done-p nil
  "Non-nil when the Kotoni runtime has been initialized.")

(defun ktn-setup ()
  "Initialize Ktn tables and dictionary instances safely."
  (unless ktn--setup-done-p
    (when (fboundp #'ccc-setup)
      (ccc-setup))
    (ktn--load-stats)
    (ktn--setup-internal)
    (setq ktn--setup-done-p t)))

(defun ktn--setup-internal ()
  (unless (and (boundp 'ktn-roma-exact-hash)
               ktn-roma-exact-hash)
    (ktn-setup-roma-table))

  (unless ktn-dictionaries
    (setq ktn-dictionaries (list (make-ktn-dictionary :path ktn-jisyo-file :data nil))))
    
  (dolist (dict ktn-dictionaries)
    (unless (ktn-dictionary-data dict)
      (ktn--load-dictionary-data dict)))

  (unless (memq #'ktn-save-stats kill-emacs-hook)
    (add-hook 'kill-emacs-hook #'ktn-save-stats))

  (add-to-list 'display-buffer-alist
               (list (concat "\\`" (regexp-quote ktn-candidate-buffer-name) "\\'")
                     '(display-buffer-in-side-window)
                     '(side . bottom)
                     '(slot . 0)
                     '(window-height . fit-window-to-buffer)
                     '(window-parameters . ((no-other-window . t) (no-delete-other-windows . t)))))
  t)

(provide 'kotoni-ui)
;;; kotoni-ui.el ends here
