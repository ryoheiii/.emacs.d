;;; my-test-cpp-lane.el --- 文法レーンと必須テストの検証 -*- lexical-binding: t; -*-
;;; Commentary:
;; 文法や外部ツールの有無で必要な skip だけを許可し、想定外 skip を検出する。
;;; Code:
(require 'ert)
(require 'cl-lib)
(defconst my-test-cpp-lane--ts-tests
  '(my-test-cpp-config-c-ts-indent-google-equivalent
    my-test-cpp-config-c-ts-error-indent
    my-test-cpp-config-c-ts-error-indent-scope
    my-test-cpp-config-c-ts-error-context-preserves-point
    my-test-cpp-config-c-ts-electric-typing
    my-test-cpp-config-treesit-large-source-has-working-mode
    my-test-cpp-config-outline-dwim-ts))
(defconst my-test-cpp-lane--cc-tests
  '(my-test-cpp-config-google-style my-test-cpp-config-treesit-fallback))
(defun my-test-cpp-lane-run ()
  "指定レーンで ERT を実行し、不足と予期しない skip を拒否する。"
  (let* ((lane (or (getenv "TEST_TREESIT_EXPECT") "auto"))
         (ready (my/treesit-cc-grammar-ready-p 'cpp))
         (allowed (append (if ready my-test-cpp-lane--cc-tests my-test-cpp-lane--ts-tests)
                          (when (executable-find "irony-server")
                            '(my-test-cpp-config-irony-server-detection))
                          (unless (and (fboundp 'treesit-available-p) (treesit-available-p))
                            '(my-test-cpp-config-treesit-grammar-dir-isolated))
                          (unless (and (executable-find "global") (executable-find "gtags"))
                            '(my-test-cpp-config-gtags-real-candidates
                              my-test-cpp-config-gtags-real-file-patterns
                              my-test-cpp-config-gtags-cache-real-refresh
                              my-test-cpp-config-lsp-workspace-symbol-real-gtags-regexp))
                          (unless (executable-find "clangd")
                            '(my-test-cpp-config-lsp-live-clangd))
                          (unless (executable-find "python3")
                            '(my-test-cpp-config-lsp-timeout-real-jsonrpc)))))
    (unless (member lane '("auto" "with" "without")) (error "不正な文法レーン"))
    (when (equal lane "with")
      (unless (and ready (my/treesit-cc-grammar-ready-p 'c))
        (error "with レーンには C/C++ 両文法が必要です")))
    (when (and (equal lane "without")
               (or ready (my/treesit-cc-grammar-ready-p 'c)))
      (error "without レーンに文法が見つかりました"))
    (let ((selected (mapcar #'ert-test-name (ert-select-tests '(tag :cpp-config) t))))
      (dolist (name (append my-test-cpp-lane--ts-tests my-test-cpp-lane--cc-tests))
        (unless (memq name selected)
          (error "必須テストが実行対象にありません: %s" name))))
    (let ((stats (ert-run-tests-batch '(tag :cpp-config))))
      (dolist (test (ert-select-tests '(tag :cpp-config) t))
        (when (and (ert-test-skipped-p (ert-test-most-recent-result test))
                   (not (memq (ert-test-name test) allowed)))
          (error "予期しない skip: %s" (ert-test-name test))))
      (kill-emacs (if (zerop (ert-stats-completed-unexpected stats)) 0 1)))))

(ert-deftest my-test-cpp-lane-python-skip-policy ()
  "Python が無いときだけ対応する skip を許可し、他の skip は失敗にする。"
  :tags '(:cpp-config)
  (dolist (case '((nil my-test-cpp-config-lsp-timeout-real-jsonrpc t)
                  (t my-test-cpp-config-lsp-timeout-real-jsonrpc nil)
                  (nil my-test-cpp-lane-unexpected-skip nil)))
    (let* ((python-available (nth 0 case))
           (skipped (nth 1 case))
           (allowed (nth 2 case))
           (selected
            (append
             (mapcar (lambda (name) (make-ert-test :name name :body #'ignore))
                     (append my-test-cpp-lane--ts-tests my-test-cpp-lane--cc-tests))
             (list (make-ert-test :name skipped :body #'ignore
                                  :most-recent-result
                                  (make-ert-test-skipped :condition '(ert-test-skipped)
                                                         :backtrace nil :infos nil)))))
           exit-status)
      ;; ERT の再帰実行を避け、レーンの実際の許可判定と終了コードだけを通す。
      (cl-letf (((symbol-function 'getenv) (lambda (&rest _) "without"))
                ((symbol-function 'my/treesit-cc-grammar-ready-p) (lambda (&rest _) nil))
                ((symbol-function 'executable-find)
                 (lambda (name &rest _)
                   (and python-available (equal name "python3") "/fixture/python3")))
                ((symbol-function 'ert-select-tests) (lambda (&rest _) selected))
                ((symbol-function 'ert-run-tests-batch) (lambda (&rest _) nil))
                ((symbol-function 'ert-stats-completed-unexpected) (lambda (_) 0))
                ((symbol-function 'kill-emacs) (lambda (status &rest _) (setq exit-status status))))
        (if allowed
            (progn (my-test-cpp-lane-run) (should (eql exit-status 0)))
          (let ((error (should-error (my-test-cpp-lane-run))))
            (should (string-match-p "予期しない skip" (error-message-string error)))))))))
(provide 'my-test-cpp-lane)
;;; my-test-cpp-lane.el ends here
