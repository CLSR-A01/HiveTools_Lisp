;;功  能：选择集转-->图元名列表
;;参  数：选择集名称
;;返  回：图元名列表-->排序与选集内的排序是对应的。
(defun HT-SS->List (ss / ename_lst i en)
  (setq i (sslength ss)
    ename_lst '()
  )
  (while (setq en (ssname ss (setq i (1- i))))
    (setq ename_lst (cons en ename_lst))
  )
  ename_lst
)



