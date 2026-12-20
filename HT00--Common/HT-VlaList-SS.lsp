;;功  能：VLA图元名列表转-->选择集
;;参  数：VLA图元名列表
;;返  回：选择集名称 --> 排序与输入的列表是成对应关系的。
(defun HT-VlaList->SS (obj_lst / i en ss)
  (setq
    i -1
    ss (ssadd)
  )
  (repeat (length obj_lst)
    (setq en (vlax-vla-object->ename (nth (setq i (1+ i)) obj_lst)))
    (ssadd en ss)
  )
  ss
)

