;;功 能：建立圆 (输入参数都不要带组码)
;;参 数：点坐标--半径--图层字符串/nil
;;参 数：---------------------------------------------------------
;;返 回：新建对象的图元名
(defun HT-Make-Circle (pt rad lay / ent)
  (if lay
    (setq lay (cons 8 lay))
  )
  (setq ent
    (vl-remove-if 'null
      (list
        '(0 . "CIRCLE")
        '(100 . "AcDbEntity")
        '(100 . "AcDbCircle")
        lay
        (cons 10 pt)
        (cons 40 rad)
      );list
    ) ;vl-remove-if
  )  ;setq
  (if (entmake ent)
    (entlast)
    nil
  )
)