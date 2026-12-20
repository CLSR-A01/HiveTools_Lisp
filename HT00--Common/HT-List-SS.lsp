;;功  能：图元名列表转-->选择集
;;参  数：图元名列表
;;返  回：图元在选择集中的排序与输入的列表是成对应关系的。
(defun HT-List->SS (ename_lst / i en ss)
  (setq i -1
    ss (ssadd))
  (repeat (length ename_lst)
    (setq  en (nth (setq i (1+ i)) ename_lst))
    (ssadd en ss)
  )
  ss
)
