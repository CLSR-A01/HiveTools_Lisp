;;功  能：以CP方式选择实体并移动
;;语  法：(函数名称 cp点表 移动基点 目标点)
;;返  回：返回nil
(defun HT-Move-Cp (pt_lst pt1 pt2 / ss)
  (setq ss (ssget "_CP" pt_lst))
  (vl-cmdf "_.MOVE" ss "" pt1 pt2)
)