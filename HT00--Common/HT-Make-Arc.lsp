;;功 能：建立圆弧 (输入参数都不要带组码)
;;参 数：点坐标--半径--起点角度(弧度制)--终点角度(弧度制)--图层字符串/nil
;;参 数：----------------------------------------------------------------
;;返 回：新建对象的图元名
(defun HT-Make-Arc (pt rad start_ang eng_ang lay / ent)
  (if lay
    (setq lay (cons 8 lay))
  )
  (setq ent
    (vl-remove-if 'null
      (list
        '(0 . "ARC")
        '(100 . "AcDbEntity")
        '(100 . "AcDbCircle")
        lay
        (cons 10 pt)
        (cons 40 rad)
        (cons 50 start_ang)
        (cons 51 eng_ang)
      );list
    ) ;vl-remove-if
  )  ;setq
  (if (entmake ent)
    (entlast)
    nil
  )
)