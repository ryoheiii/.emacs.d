;;; my-breadcrumb.el --- 多数の関数を持つ breadcrumb 索引の構築 -*- lexical-binding: t; -*-
;;; Commentary:
;; breadcrumb の通常 Imenu 索引では、葉を追加するたびに vconcat すると
;; N 関数で合計 N(N+1)/2 要素をコピーする。リストに集めて一度だけベクトル化し、
;; 整列と位置検索は上流と同じ規則を保つ。範囲付きの LSP 索引には介入しない。
;;; Code:

(require 'cl-lib)
(defvar breadcrumb--ipath-plain-cache)

(defun my/breadcrumb-build-plain-cache (index-alist _position)
  "INDEX-ALIST の通常索引キャッシュを線形コピーで準備する。
`breadcrumb--ipath-plain' の before 助言として使う。_POSITION の検索は
元の関数に任せる。文字属性・位置変換・整列順序は元のキャッシュと同じにする。"
  (unless breadcrumb--ipath-plain-cache
    (let (entries)
      (cl-labels
          ((visit (node &optional path siblings)
             (setq path (cons (car node) path))
             (if (consp (cdr node))
                 (mapc (lambda (child) (visit child path (cdr node))) (cdr node))
               (put-text-property 0 1 'breadcrumb-siblings (cdr siblings) (car path))
               (push (cons (cl-etypecase (cdr node)
                             (number (cdr node))
                             (marker (+ (cdr node) 0))
                             (overlay (overlay-start (cdr node))))
                           path)
                     entries))))
        ;; 不正な位置等で例外になっても、それ以前の葉は上流と同じ順で残す。
        ;; 空索引は nil のままにし、元の関数が出す例外も変えない。
        (unwind-protect
            (mapc (lambda (node) (visit node nil index-alist)) index-alist)
          (setq breadcrumb--ipath-plain-cache
                (and entries (vconcat (nreverse entries)))))
        (setq breadcrumb--ipath-plain-cache
              (cl-sort breadcrumb--ipath-plain-cache #'< :key #'car))))))

(provide 'my-breadcrumb)
;;; my-breadcrumb.el ends here
