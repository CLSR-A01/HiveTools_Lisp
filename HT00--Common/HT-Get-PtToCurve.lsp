;;计算点 p 到直线(p1 p2)的垂足点
(defun HT-Get-PtToLinePedalPoint (p p1 p2 / norm)
  (setq
    norm (mapcar '- p2 p1)
    p1   (trans p1 0 norm)
    p    (trans p 0 norm)
  )
  (trans (list (car p1) (cadr p1) (caddr p)) norm 0)
)

;;计算点 p 到直线(p1 p2)的垂直距离
(defun HT-Get-PtToLineVerticalDistance (p p1 p2)
  (abs (car (trans (mapcar '- p p1) 0 (mapcar '- p2 p1))))
)