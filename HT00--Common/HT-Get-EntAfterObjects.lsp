;;功  能: 取指定图元名之后的所有图元名列表
;;参  数: 图元名
;;返  回: 图元名列表
(defun HT-Get-EntAfterObjects (ename / lst next_en)
  (setq lst '())
  (while (setq next_en (entnext ename))
    (setq
      lst (cons next_en lst)
      ename next_en
    )
  )
  (reverse lst)
)
