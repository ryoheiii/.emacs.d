;;; my-eglot-imenu.el --- 多数の LSP シンボルの位置変換 -*- lexical-binding: t; -*-

;;; Commentary:
;; Emacs 31 は範囲の端点ごとに先頭から行を数え直す。
;; Imenu は索引単位、xref は未訪問ファイルの一時バッファ内で行頭を再利用する。

;;; Code:

(require 'cl-lib)
(require 'xref)

(declare-function eglot-uri-to-path "eglot" (uri))
(declare-function eglot--current-server-or-lose "eglot")
(defvar eglot--servers-by-xrefed-file)
(defvar eglot--temp-location-buffers)

(defvar eglot-move-to-linepos-function)
(defvar my/eglot-imenu--ranges nil
  "現在の変換の (BUFFER TICK ENCODING RANGE-TABLE)。変換終了時に破棄する。")
(defvar-local my/eglot-xref--line nil
  "Eglot の一時バッファだけに保持する (パス 変更時点 行番号 行頭位置)。")

(defun my/eglot--standard-linepos-p ()
  (memq eglot-move-to-linepos-function
        '(eglot-move-to-utf-8-linepos eglot-move-to-utf-16-linepos
          eglot-move-to-utf-32-linepos)))

(defun my/eglot-imenu--position-key (position)
  "正常な LSP POSITION を (LINE . CHARACTER) にする。異常値は nil。"
  (let ((line (plist-get position :line))
        (character (plist-get position :character)))
    (when (and (fixnump line) (>= line 0)
               (fixnump character) (>= character 0))
      (cons line character))))

(defun my/eglot-xref--item (file range)
  "FILE の一時バッファで単一行の RANGE を直前の行頭から変換する。"
  (let ((start (my/eglot-imenu--position-key (plist-get range :start)))
        (end (my/eglot-imenu--position-key (plist-get range :end)))
        (tick (buffer-chars-modified-tick)))
    (when (and start end (= (car start) (car end)) (< (cdr start) (cdr end))
               (my/eglot--standard-linepos-p) (not (buffer-narrowed-p)))
      (save-excursion
        (let ((prev (and (eq tick (cadr my/eglot-xref--line)) my/eglot-xref--line)))
          (goto-char (or (nth 3 prev) (point-min)))
          (forward-line (- (car start) (or (nth 2 prev) 0))))
        ;; 最終改行のない EOF は行頭として記憶しない。
        (unless (eobp)
          (let* ((bol (point))
                 (text (buffer-substring bol (line-end-position)))
                 (column (save-excursion
                           (funcall eglot-move-to-linepos-function (cdr start))
                           (- (point) bol))))
            (setq my/eglot-xref--line (list file tick (car start) bol))
            (funcall eglot-move-to-linepos-function (cdr end))
            (add-face-text-property column (- (point) bol) 'xref-match t text)
            (xref-make-match text (xref-make-file-location file (1+ (car start)) column)
                             (- (point) bol column))))))))

(defun my/eglot-xref-match (orig name uri range)
  "URI の初回や訪問中のファイルは ORIG に任せ、同じ一時バッファの後続参照だけを処理する。"
  (or (when-let* ((buf (gethash uri eglot--temp-location-buffers))
                  ((buffer-live-p buf))
                  (file (or (car (buffer-local-value 'my/eglot-xref--line buf))
                            (eglot-uri-to-path uri)))
                  ;; 別のプロジェクトから同じヘッダへ飛ぶときは Eglot に再登録させる。
                  ((eq (gethash file eglot--servers-by-xrefed-file)
                       (eglot--current-server-or-lose)))
                  ((not (get-file-buffer file))))
        (with-current-buffer buf (my/eglot-xref--item file range)))
      (funcall orig name uri range)))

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
  (if (not (my/eglot--standard-linepos-p))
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
