;;判断三点是否共线
;;参数为三个点坐标
(defun HT-Pts-3ptsColinear (pt1 pt2 pt3 / dis1 dis2 dis3 tol)
  (setq
    tol  1e-5
    dis1  (distance pt1 pt2)
    dis2  (distance pt2 pt3)
    dis3  (distance pt1 pt3)
  )
  (if (or
        (equal (+ dis3 dis2) dis1 tol)
        (equal (+ dis1 dis2) dis3 tol)
        (equal (+ dis1 dis3) dis2 tol)
      )
    t
    nil
  )
)