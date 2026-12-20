;;功  能：判断二维曲线是否为闭合状态
;;参  数：ename / dxfent
;;返  回：闭合返回 T  否则返回nil
(defun HT-Curve-IsClosed (ename / ent na)
  (if (listp ename)
    (setq ent ename)
    (setq ent (entget ename))
  )
  (setq na (cdr (assoc 0 ent)))
  (cond
    ((wcmatch na "CIRCLE") T)
    ((wcmatch na "ELLIPSE")          (equal (cdr (assoc 42 ent)) (* pi 2) 1e-14))
    ((wcmatch na "SPLINE,*POLYLINE") (= 1 (logand (cdr (assoc 70 ent)) 1)))
    (t nil)
  )
)
