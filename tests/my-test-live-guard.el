;;; my-test-live-guard.el --- 実操作テストの成功条件を保護 -*- lexical-binding: t; -*-
;;; Commentary:
;; モジュールの読込漏れ、動かない tree-sitter、非同期エラーを成功にしない。
;;; Code:

(require 'ert)
(require 'cl-lib)
(declare-function treesit-parser-list "treesit.c" (&optional buffer))

(defconst my-test-live-guard--error-regexp
  (concat "^\\(?:[Ee]rror in \\(?:process sentinel\\|process filter\\|timer\\)"
          "\\|Error running"
          "\\|An error occurred in diff-hl--update:\\).*"))

(defun my-test-live-guard-start ()
  "検証プロセス内ではログを切り詰めず、早い時点の非同期エラーも残す。"
  (setq message-log-max t))

(defun my-test-live-guard-finish (success)
  "検査が SUCCESS のときだけ今回の起動の完走を記録して終了する。"
  (when success
    (with-temp-file (expand-file-name
                     (concat "tty-complete-" (getenv "MY_TTY_TEST_PHASE"))
                     user-emacs-directory)))
  (kill-emacs (if success 0 1)))

(defun my-test-live-guard-errors (&optional buffer)
  "BUFFER に記録された既知の非同期エラー行を返す。既定は *Messages*。"
  (with-current-buffer (or buffer "*Messages*")
    (save-excursion
      (goto-char (point-min))
      (let (errors)
        (while (re-search-forward my-test-live-guard--error-regexp nil t)
          (push (match-string-no-properties 0) errors))
        (nreverse errors)))))

(defun my-test-live-guard-required-tests (modules selector)
  "MODULES の代表テストが SELECTOR に含まれることを検査する。
MODULES は (FEATURE . TEST-NAME) のリスト。全テスト名の重複管理はしない。"
  (let ((selected (mapcar #'ert-test-name (ert-select-tests selector t))))
    (dolist (entry modules)
      (unless (featurep (car entry))
        (error "必須テストモジュールが未読込です: %s" (car entry)))
      (unless (memq (cdr entry) selected)
        (error "必須の代表テストが実行対象にありません: %s" (cdr entry))))))

(defun my-test-live-guard-major-mode (expected)
  "現在のメジャーモードが EXPECTED であり、ts モードなら解析可能か検査する。"
  (unless (eq major-mode expected)
    (error "モード選択が不正です: actual=%s expected=%s" major-mode expected))
  (when (and (memq expected '(c-ts-mode c++-ts-mode))
             (not (treesit-parser-list)))
    (error "tree-sitter のパーサーがありません: %s" expected)))

(ert-deftest my-test-live-guard-rejects-missing-modules-and-tests ()
  "読込漏れと代表テストのタグ欠落を拒否する。"
  :tags '(:tty-live :live-guard)
  (let ((module 'my-test-live-guard)
        (test 'my-test-live-guard-rejects-missing-modules-and-tests))
    (my-test-live-guard-required-tests (list (cons module test)) '(tag :tty-live))
    (should-error (my-test-live-guard-required-tests
                   (list (cons 'my-test-live-guard-absent-module test)) '(tag :tty-live)))
    (should-error (my-test-live-guard-required-tests
                   (list (cons module test)) '(tag :absent-live-guard-selector)))))

(ert-deftest my-test-live-guard-retains-and-detects-async-errors ()
  "上限を超える通常ログの後も、捕捉済み diff-hl エラーと非同期例外を検出する。"
  :tags '(:tty-live :live-guard)
  (let ((message-log-max 1))
    (my-test-live-guard-start)
    (should (eq message-log-max t)))
  (with-temp-buffer
    (insert "An error occurred in diff-hl--update: (error fixture)\n")
    (dotimes (_ 1500) (insert "通常のログ\n"))
    (insert "Error in process sentinel: (error fixture)\n"
            "Error running timer: (error fixture)\n")
    (should (= (length (my-test-live-guard-errors (current-buffer))) 3))))

(ert-deftest my-test-live-guard-rejects-wrong-mode-and-missing-parser ()
  "文法ありで cc-mode へ戻った場合と、名前だけ ts の状態を拒否する。"
  :tags '(:tty-live :live-guard)
  (with-temp-buffer
    (setq major-mode 'c-mode)
    (my-test-live-guard-major-mode 'c-mode)
    (should-error (my-test-live-guard-major-mode 'c-ts-mode))
    (setq major-mode 'c-ts-mode)
    (cl-letf (((symbol-function 'treesit-parser-list) (lambda (&optional _) nil)))
      (should-error (my-test-live-guard-major-mode 'c-ts-mode)))
    (cl-letf (((symbol-function 'treesit-parser-list) (lambda (&optional _) '(parser))))
      (my-test-live-guard-major-mode 'c-ts-mode))))

(provide 'my-test-live-guard)
;;; my-test-live-guard.el ends here
