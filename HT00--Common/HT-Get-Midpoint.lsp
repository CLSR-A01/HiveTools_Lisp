;;功  能：获取两点的中点
(defun HT-Get-Midpoint (pt1 pt2)
  (mapcar '(lambda (x) (* x 0.5)) (mapcar '+ pt1 pt2))
)
