;;; my-eglot-imenu.el --- 多数の LSP シンボルの位置変換 -*- lexical-binding: t; -*-

;;; Commentary:
;; Emacs 31 の DocumentSymbol 変換は端点ごとに先頭から行を数え直す。
;; 変換中だけ位置を共有し、階層・名前・プロパティの生成は Eglot に任せる。

;;; Code:

(require 'cl-lib)

(defvar eglot-move-to-linepos-function)
(defvar my/eglot-imenu--ranges nil
  "現在の変換の (BUFFER TICK ENCODING RANGE-TABLE)。変換終了時に破棄する。")

(defun my/eglot-imenu--position-key (position)
  "正常な LSP POSITION を (LINE . CHARACTER) にする。異常値は nil。"
  (let ((line (plist-get position :line))
        (character (plist-get position :character)))
    (when (and (fixnump line) (>= line 0)
               (fixnump character) (>= character 0))
      (cons line character))))

(defun my/eglot-imenu--range-table (symbols)
  "SYMBOLS の全端点を行順に変換した eq ハッシュを返す。
異常な位置は Eglot 本来の警告・エラーへ委ねるため nil を返す。"
  (let ((pending (append symbols nil))
        (positions (make-hash-table :test #'equal))
        (ranges (make-hash-table :test #'eq))
        invalid ordered)
    (while (and pending (not invalid))
      (let* ((symbol (pop pending))
             (range (plist-get symbol :range))
             (start (my/eglot-imenu--position-key (plist-get range :start)))
             (end (my/eglot-imenu--position-key (plist-get range :end))))
        (if (not (and start end))
            (setq invalid t)
          (puthash start nil positions)
          (puthash end nil positions)
          (puthash range (cons start end) ranges)
          (setq pending (nconc (append (plist-get symbol :children) nil) pending)))))
    (unless invalid
      (maphash (lambda (key _) (push key ordered)) positions)
      (setq ordered (sort ordered (lambda (a b) (< (car a) (car b)))))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (let ((line 0) (line-start (point)))
            (dolist (position ordered)
              ;; 同じ行の端点は保持した行頭へ戻す。EOF を forward-line 0
              ;; で巻き戻すと、最終改行なしの範囲外行を最終行と誤認する。
              (goto-char line-start)
              (unless (= line (car position))
                (forward-line (- (car position) line))
                (setq line (car position) line-start (point)))
              (unless (eobp)
                (funcall eglot-move-to-linepos-function (cdr position)))
              (puthash position (point) positions)))))
      (maphash (lambda (range ends)
                 (puthash range (cons (gethash (car ends) positions)
                                      (gethash (cdr ends) positions)) ranges))
               ranges)
      ranges)))

(defun my/eglot-imenu-cache-ranges (orig symbols)
  "ORIG の SYMBOLS 変換中だけ、全シンボルの位置を共有する。
JSONRPC の待機区間を含めず、返却済みの DocumentSymbol の変換へ限定する。"
  (if (not (memq eglot-move-to-linepos-function
                 '(eglot-move-to-utf-8-linepos eglot-move-to-utf-16-linepos
                   eglot-move-to-utf-32-linepos)))
      (funcall orig symbols)
    (let* ((buffer (current-buffer))
           (tick (buffer-chars-modified-tick))
           (encoding eglot-move-to-linepos-function)
           (table (my/eglot-imenu--range-table symbols))
           (my/eglot-imenu--ranges (and table (list buffer tick encoding table))))
      (funcall orig symbols))))

(defun my/eglot-imenu-cached-range (orig range &optional markers)
  "索引変換中の RANGE を再利用する。それ以外は ORIG へ委ねる。
MARKERS が非 nil なら新しいマーカーを作る。編集や別バッファへの再入で
保持した位置が無効になった場合も、本来の変換へ戻す。"
  (let ((context my/eglot-imenu--ranges) region)
    (if (and context
             (eq (car context) (current-buffer))
             (= (nth 1 context) (buffer-chars-modified-tick))
             (eq (nth 2 context) eglot-move-to-linepos-function)
             (setq region (gethash range (nth 3 context))))
        (if markers
            (cons (copy-marker (car region)) (copy-marker (cdr region)))
          (cons (car region) (cdr region)))
      (funcall orig range markers))))

(provide 'my-eglot-imenu)
;;; my-eglot-imenu.el ends here
