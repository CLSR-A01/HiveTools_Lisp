;;功  能: 去掉表内重复元素
;;参  数: 列表，不支持深层嵌套比对
;;返  回: 去重后的列表
(defun HT-List-RemoveRepeat (lst)
  (if lst
    (cons (car lst) (HT-List-RemoveRepeat (vl-remove (car lst) lst)))
  )
)

