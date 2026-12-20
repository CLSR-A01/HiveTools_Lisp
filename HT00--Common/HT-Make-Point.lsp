;;功 能：建立点 (输入参数都不要带组码)
;;参 数：点坐标---图层字符串/nil
;;参 数：---------------------------------------------------------
;;返 回：新建对象的图元名
(defun HT-Make-Point (pt lay / ent)
  (if lay
    (setq lay (cons 8 lay))
  )
  (setq ent
    (vl-remove-if 'null
      (list
        '(0 . "POINT")
        '(100 . "AcDbEntity")
        '(100 . "AcDbPoint")
        lay
        (cons 10 pt)
      );list
    ) ;vl-remove-if
  )  ;setq
  (if (entmake ent)
    (entlast)
    nil
  )
)