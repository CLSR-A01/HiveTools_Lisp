;;功  能：选择集转--> VLA图元名列表
;;参  数：选择集名称
;;返  回：vla名称列表-->排序与选集内的排序是对应的。
(defun HT-SS->VlaList (ss / obj_lst i obj)
  (setq i (sslength ss)
    obj_lst '()
  )
  (while (setq obj (ssname ss (setq i (1- i))))
    (setq obj (vlax-ename->vla-object obj))
    (setq obj_lst (cons obj obj_lst))
  )
  obj_lst
)


