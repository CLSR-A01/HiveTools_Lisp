;;功  能：图元名列表转--> VLA图元名列表
;;参  数：图元名列表
;;返  回：输出的VLA图元名列表的排序与原图元名列表内的排序是对应的。
(defun HT-List->VlaList (ename_lst / i obj_lst obj)
  (setq i (length ename_lst)
    obj_lst '()
  )
  (repeat i
    (setq obj (vlax-ename->vla-object (nth (setq i (1- i)) ename_lst)))
    (setq obj_lst (cons obj obj_lst))
  )
  obj_lst
)


