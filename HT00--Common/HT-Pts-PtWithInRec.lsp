;;功  能: 判断点是否在简易四多边形内
;;参  数: pt pts(矩形点表)
;;返  回: 在矩形内返回 T  否则返回 nil
(defun HT-Pts-PtWithInRec (pt pts / dis dis1 dis2 i insPt maxPt minPt next num pt1 pt2 pta return x xx y yy)
  (foreach i pts
    (setq
      x (car i)
      y (cadr i)
      xx (cons x xx)
      yy (cons y yy)
    )
  )
  (setq
    xx (vl-sort xx '<)
    yy (vl-sort yy '<)
  )
  ;;取多边形最大正交对角距离
  (setq minPt (list (car  xx) (car  yy)))
  (setq maxPt (list (last xx) (last yy)))
  (setq dis  (distance minPt maxPt))
  (setq dis1 (distance minPt pt))
  (setq dis2 (distance pt maxPt))

  (setq
    pta (list (+ (car pt) dis dis1 dis2) (cadr pt))
    i 0
    num 0
    pts (append pts (list (car pts)))
    next T
    return nil
  )
  (repeat (1- (length pts))
    (setq
      pt1 (nth i pts)
      pt2 (nth (setq i (1+ i)) pts)
    )
    (setq insPt (inters pt pta pt1 pt2 T))
    (if insPt
      (setq num (1+ num))
    )
    (if (equal (HT-Get-PtToLineVerticalDistance pt pt1 pt2) 0.0 0.0001)
      (setq next nil)
    )
  )
  (if next
    (cond
      ((= num 1) (setq return T))
      ((and (> num 1)(= (rem num 2) 1)) (setq return T))
      (T return)
    )
    return
  )
)

