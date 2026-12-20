;;将当前文档中所有图层名称插入到当前空间
(defun HT-QT-LayText (/ lst n pt)
  (setq lst (HT-Get-LayerList "LAYER"))
  (setq pt (getpoint "文字插入点: ")
    n  0
  )
  (foreach name lst
    (entmake (list
               '(0 . "TEXT")
               (cons 8 name)
               '(100 . "AcDbText")
               (cons 10 (list (car pt) (- (cadr pt) n)))
               '(40 . 1000)
               (cons 1 name)
             )
    )
    (setq n (+ n 1500.0))
  )
  (princ)
)