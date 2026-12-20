;;功  能：获取当前文档中的所有图层列表
;;参  数：table_name 符号表名称
(defun HT-Get-LayerList (table_name / d r)
  (while (setq d (tblnext table_name (null d)))
    (setq r (cons (cdr (assoc 2 d)) r))
  )
)