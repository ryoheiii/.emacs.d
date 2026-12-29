;;; 29-scoring.el --- スコアリング・履歴の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; Prescient, Flx ベースの補完スコアリングと履歴管理

;;; Code:

(defvar-local my/input-query nil
  "補完候補のスコアリングに使う入力文字列。")

;;; Flx - 柔軟なスコアリング
(use-package flx
  :straight t
  :after prescient
  :config
  ;; 入力文字を抽出
  (defun my/store-input-query (string &rest _args)
    "現在の補完入力から文字属性と空白を除き、スコア計算用に保存する。"
    (setq my/input-query (string-replace " " "" (substring-no-properties string))))
  (advice-add 'completion-all-completions :before #'my/store-input-query)

  ;; スコアのキャッシュ
  (defvar my/flx-cache (make-hash-table :test 'equal :size 1000))

  (defun my/get-flx-score (str query)
    "STR と QUERY のスコアを返し、一致なしの nil もキャッシュする。"
    (let ((cached (gethash (cons str query) my/flx-cache 'missing)))
      (if (eq cached 'missing)
          ;; 一時エラーは記録せず、次回の補完で従来どおり再試行する。
          (condition-case nil
              ;; 表示用の属性に含まれるマーカーなどを両キャッシュに残さない。
              (let ((plain (substring-no-properties str)))
                (puthash (cons plain query)
                         (car (flx-score plain query flx-file-cache)) my/flx-cache))
            (error nil))
        cached)))

  (defun my/flx-tiebreaker (c1 c2)
    (if (and (> (length my/input-query) 2)
             (< (length c1) 100)
             (< (length c2) 100))
        (let ((score1 (my/get-flx-score c1 my/input-query))
              (score2 (my/get-flx-score c2 my/input-query)))
          (cond ((and (integerp score1) (integerp score2))
                 (cond ((> score1 score2) -1)
                       ((< score1 score2) 1)
                       (t (- (length c1) (length c2)))))
                (t 0)))
      (- (length c1) (length c2))))

  (setq prescient-tiebreaker #'my/flx-tiebreaker)

  (defun my/prescient-limit-flx (original candidates)
    "候補が多いときは ORIGINAL の履歴・頻度・長さによる整列だけを使う。"
    ;; 解析結果は候補一覧約 2 回分、軽いスコアはその 10 回分の絞り込みまで残す。
    ;; 同じ一覧の比較中にキャッシュを捨てないよう、整列の前に判定する。
    (when (or (>= (hash-table-count flx-file-cache) 6000)
              (>= (hash-table-count my/flx-cache) 60000))
      (my/clear-flx-cache))
    ;; Vertico と Corfu が表示件数を更新するのは整列後。比較のたびに前回の
    ;; 表示件数を参照せず、今回の候補リストを上限まで一度だけ確認する。
    (if (and (eq prescient-tiebreaker #'my/flx-tiebreaker)
             (not (length< candidates 3000)))
        (let ((prescient-tiebreaker nil))
          (funcall original candidates))
      (funcall original candidates)))
  (advice-add 'prescient-sort :around #'my/prescient-limit-flx)

  (defun my/clear-flx-cache ()
    "スコアと、Flx が候補ごとに保持する解析結果をまとめて解放する。"
    (clrhash my/flx-cache)
    (setq flx-file-cache (flx-make-filename-cache)))

  ;; 設定を再評価してもタイマーを重複して登録しない。
  (defvar my/flx-cache-timer (run-with-timer 3600 3600 #'my/clear-flx-cache)))

;;; Prescient - 補完履歴とスコアリング
(use-package prescient
  :straight t
  :custom
  (prescient-aggressive-file-save t)
  (prescient-save-file (my-set-history "prescient-save.el"))
  :config
  ;; 履歴の読み込みは初回の整列まで Prescient 自身が遅延する。
  (prescient-persist-mode 1))

;;; Vertico-prescient - `vertico` 用のスコアリング
(use-package vertico-prescient
  :straight t
  :after vertico
  :config
  (setq vertico-prescient-enable-filtering nil)
  (vertico-prescient-mode +1))

;;; Corfu-prescient - `corfu` 用のスコアリング
(use-package corfu-prescient
  :straight t
  :after corfu
  :config
  (with-eval-after-load 'orderless
    (setq corfu-prescient-enable-filtering nil))
  (corfu-prescient-mode +1))

(provide '29-scoring)
;;; 29-scoring.el ends here
