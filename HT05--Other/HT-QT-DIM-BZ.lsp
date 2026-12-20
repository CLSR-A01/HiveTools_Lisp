;;多段线边长标注(标在逆时针正方向)
(defun HT-QT-DIM-BZ (/ ang1 bc bcheight bj bugle cp dimscale flag gg kgb midpt ms n np obj pen pi2 pianju pt rr style xc zjp zjws)
  ;;;构造text
  (defun HT-AddText (obj textString insertionPoint height xz kb qx alignment style / err obj1)
    (setq obj1 (vla-addtext obj textString  (vlax-3d-point insertionPoint)  height))
    (vla-put-Rotation obj1 xz)
    (vla-put-ScaleFactor obj1 kb)
    (vla-put-ObliqueAngle obj1 qx)
    (vla-put-alignment obj1 alignment)
    (if (/= alignment acalignmentLeft)
      (vla-put-TextalignmentPoint obj1 (vlax-3d-point insertionPoint))
      (vla-put-insertionPoint obj1 (vlax-3d-point insertionPoint))
    )
    (vl-catch-all-apply 'vla-put-StyleName (list obj1 style))
    obj1
  )

  (vl-load-com)
  (setq pi2 (/ pi 2))
  (setq ms (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))
  (while (setq pen (car (entsel "\n选择多段线：")))
    (setq
      bcheight 1000     ;_ 字高
      kgb       0.8     ;_ 宽高比
      Style "standard"  ;_ 字体
      ZJWS        2     ;_ 注记位数
      DimScale    1     ;_ 边长尺度，若单位为mm,该值为1000
      flag         nil  ;_ 标注在多段线走向的右侧,T 左侧
    ) ;_ setq
    (setq pianju (* bcheight 0.7)) ;_ 边长离线距离
    (setq obj (vlax-ename->vla-object pen)
      n 0)
    (while (and (setq pt (vlax-curve-getPointAtParam obj n))
             (setq np (vlax-curve-getPointAtParam obj (1+ n)))
           ) ;_ 结束and
      (if  (/= 0.0 (setq bugle (vla-GetBulge obj n)))
        (progn
          (setq midpt (vlax-curve-getPointAtParam obj (+ 0.5 n))
            bj (* (atan (abs bugle)) 4)
            xc (* 0.5 (distance Pt np))
            gg (abs (* bugle xc))
            rr (/ (+ (* xc xc) (* gg gg)) (* 2 gg))
            ang1 (angle pt np)
            cp (polar Pt ang1 xc)
            cp (polar midpt (angle midpt cp) rr)
            bc (rtos (/ (- (vlax-curve-getDistAtParam obj (1+ n)) (vlax-curve-getDistAtParam obj n)) DimScale) 2 ZJWS)
          )
          (if flag
            (setq zjp  (polar midpt (cond ((> bugle 0)(angle midpt cp)) (t (angle  cp midpt))) pianju))
            (setq zjp  (polar midpt (cond ((> bugle 0)(angle  cp midpt))(t (angle midpt cp))) pianju))
          )
          (if (not (or (and (>= ang1 0) (< ang1 (* 0.666666 pi))) (and (> ang1 (* 1.666666 pi)) (< ang1 (* 2.0 pi)))))
            (setq ang1 (- ang1 pi))
          )
          (HT-AddText ms bc  zjp  bcheight ang1 kgb 0 acalignmentMiddle Style)
        );progn
        (progn
          (setq midpt (vlax-curve-getPointAtParam obj (+ 0.5 n))
            ang1 (angle pt np)
            bc (rtos (/ (- (vlax-curve-getDistAtParam obj (1+ n)) (vlax-curve-getDistAtParam obj n)) DimScale)  2 ZJWS)
          )
          (if flag
            (setq zjp (polar midpt (+ pi2 ang1) pianju))
            (setq zjp (polar midpt (- ang1 pi2) pianju))
          )
          (if (not (or (and (>= ang1 0) (< ang1 (* 0.666666 pi))) (and (> ang1 (* 1.666666 pi)) (<= ang1 (* 2.0 pi)))))
            (setq ang1 (- ang1 pi))
          )
          (HT-AddText ms bc  zjp  bcheight ang1 kgb 0 acalignmentMiddle Style)
        );progn
      ) ;_ 结束if
      (setq n (1+ n))
    ) ;_ 结束while
  )
  (princ)
)
