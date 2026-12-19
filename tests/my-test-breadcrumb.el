;;; my-test-breadcrumb.el --- breadcrumb の索引キャッシュ回帰 -*- lexical-binding: t; -*-
;;; Commentary:
;; 上流の検索・文字属性・例外と同じ結果を保ち、葉の追加ごとにベクトル全体を
;; コピーしないことを、機種依存の時間制限ではなくコピー要素数で検証する。
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'breadcrumb)

(defun my-test-breadcrumb--copy-index (value)
  "VALUE の索引を複製し、位置の marker / overlay は同じものを使う。"
  (cond ((consp value)
         (cons (my-test-breadcrumb--copy-index (car value))
               (my-test-breadcrumb--copy-index (cdr value))))
        ((stringp value) (copy-sequence value))
        (t value)))

(defun my-test-breadcrumb--call (original index position)
  "INDEX / POSITION の結果・例外・キャッシュを返す。ORIGINAL は助言を外す。"
  (let ((installed (advice-member-p #'my/breadcrumb-build-plain-cache
                                     'breadcrumb--ipath-plain))
        (breadcrumb--ipath-plain-cache nil))
    (unwind-protect
        (progn
          (when original
            (advice-remove 'breadcrumb--ipath-plain #'my/breadcrumb-build-plain-cache))
          (let ((result (condition-case error
                            (list :value (breadcrumb--ipath-plain index position))
                          (error (list :error error)))))
            (list result breadcrumb--ipath-plain-cache
                  ;; 途中で残った未整列 cache を再利用する呼出しも比較する。
                  (when (eq (car result) :error)
                    (condition-case error
                        (list :value (breadcrumb--ipath-plain index position))
                      (error (list :error error)))))))
      (when (and original installed)
        (advice-add 'breadcrumb--ipath-plain :before #'my/breadcrumb-build-plain-cache)))))

(defun my-test-breadcrumb--equivalent (index positions)
  "INDEX の POSITIONS で上流と助言後の結果と全属性を比較する。"
  (dolist (position positions)
    (let ((original (my-test-breadcrumb--call
                     t (my-test-breadcrumb--copy-index index) position))
          (actual (my-test-breadcrumb--call
                   nil (my-test-breadcrumb--copy-index index) position)))
      (should (equal-including-properties original actual)))))

(ert-deftest my-test-breadcrumb-plain-index-equivalence ()
  "未整列・重複位置・多階層と境界位置の結果・兄弟属性を維持する。"
  :tags '(:cpp-config :breadcrumb)
  (my-test-breadcrumb--equivalent
   '(("last" . 90) ("namespace" ("one" . 20)
                               ("class" ("method" . 40) ("peer" . 60)))
     ("first" . 10) ("duplicate" . 40))
   '(0 1 9 10 11 19 20 39 40 41 60 90 100))
  (let* ((index (my-test-breadcrumb--copy-index '(("one" . 1) ("two" . 3))))
         (breadcrumb--ipath-plain-cache nil))
    (breadcrumb--ipath-plain index 3)
    (should (eq (get-text-property 0 'breadcrumb-siblings (caar index))
                (cdr index)))))

(ert-deftest my-test-breadcrumb-marker-overlay-and-narrowing ()
  "marker / overlay と狭窄時も絶対位置を同じように扱う。"
  :tags '(:cpp-config :breadcrumb)
  (with-temp-buffer
    (insert (make-string 200 ?x))
    (let* ((marker (copy-marker 70))
           (overlay (make-overlay 120 140))
           (index `(("before" . 10) ("marker" . ,marker)
                    ("overlay" . ,overlay) ("after" . 180))))
      (unwind-protect
          (progn
            (narrow-to-region 50 150)
            (my-test-breadcrumb--equivalent index '(0 10 50 69 70 119 120 140 190)))
        (set-marker marker nil)
        (delete-overlay overlay)))))

(ert-deftest my-test-breadcrumb-errors-and-partial-cache ()
  "空索引・無効な位置の例外と、途中まで作られたキャッシュを維持する。"
  :tags '(:cpp-config :breadcrumb)
  (with-temp-buffer
    (insert "fixture")
    (let ((dead-marker (make-marker))
          (dead-overlay (make-overlay 1 2)))
      (delete-overlay dead-overlay)
      (dolist (index (list nil '(("" . 1)) '(("bad" . invalid))
                          '(("valid" . 3) ("bad" . invalid))
                          '(("later" . 90) ("nested" ("earlier" . 20)
                                                   ("bad" . invalid)))
                          `(("valid" . 3) ("dead" . ,dead-marker))
                          `(("valid" . 3) ("dead" . ,dead-overlay))))
        (my-test-breadcrumb--equivalent index '(1 100))))))

(ert-deftest my-test-breadcrumb-existing-cache-preserved ()
  "既存キャッシュは同じオブジェクトを使い、索引を再走査しない。"
  :tags '(:cpp-config :breadcrumb)
  (let* ((cache (vector '(10 "cached")))
         (breadcrumb--ipath-plain-cache cache))
    (should (equal (breadcrumb--ipath-plain '(("invalid" . bad)) 11) '("cached")))
    (should (eq breadcrumb--ipath-plain-cache cache)))
  (let* ((cache []) (breadcrumb--ipath-plain-cache cache))
    (should-error (breadcrumb--ipath-plain '(("one" . 1)) 1)
                  :type 'args-out-of-range)
    (should (eq breadcrumb--ipath-plain-cache cache))))

(ert-deftest my-test-breadcrumb-rich-index-unchanged ()
  "LSP の範囲付き索引は従来の経路と文字属性を使う。"
  :tags '(:cpp-config :breadcrumb)
  (let* ((index `((,(propertize "outer" 'breadcrumb-region '(10 . 100))
                   (,(propertize "inner" 'breadcrumb-region '(20 . 30))))))
         (breadcrumb--ipath-plain-cache nil))
    (should (equal-including-properties (breadcrumb-ipath index 25)
                                       (breadcrumb--ipath-rich index 25)))
    (should-not breadcrumb--ipath-plain-cache)))

(ert-deftest my-test-breadcrumb-cache-copy-is-linear ()
  "多数の関数を追加する際のベクトルコピー量を葉数の定数倍に抑える。"
  :tags '(:cpp-config :breadcrumb)
  (let* ((count 256)
         (index (cl-loop for i from 1 to count collect (cons (format "fn%d" i) i)))
         (breadcrumb--ipath-plain-cache nil)
         (original (symbol-function 'vconcat))
         (copied 0))
    (cl-letf (((symbol-function 'vconcat)
               (lambda (&rest sequences)
                 (cl-incf copied (apply #'+ (mapcar #'length sequences)))
                 (apply original sequences))))
      (should (equal (breadcrumb--ipath-plain index count) '("fn256"))))
    (should (= (length breadcrumb--ipath-plain-cache) count))
    (should (<= copied (* count 2)))))

(provide 'my-test-breadcrumb)
;;; my-test-breadcrumb.el ends here
