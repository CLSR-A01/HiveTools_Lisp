;;功  能：VLA图元名列表转--> 图元名列表
;;参  数：VLA图元名列表
;;返  回：ename图元名列表-->排序与原VLA图元名排序是对应的。
(defun HT-VlaList->List (obj_lst / en_lst i en)
  (setq
    i (length obj_lst)
    en_lst '()
  )
  (repeat i
    (setq en (vlax-vla-object->ename (nth (setq i (1- i)) obj_lst)))
    (setq en_lst (cons en en_lst))
  )
  en_lst
)
