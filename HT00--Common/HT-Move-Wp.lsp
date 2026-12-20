;;功  能：以WP方式选择实体并移动
;;语  法：(函数名称 点表 移动基点 目标点)
;;返  回：返回nil
(defun HT-Move-Wp (pt_lst pt1 pt2 / ss)
  (setq ss (ssget "_WP" pt_lst))
  (vl-cmdf "_.MOVE" ss "" pt1 pt2)
)