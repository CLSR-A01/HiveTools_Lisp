;;功 能：建立直线 (输入参数都不要带组码)
;;参 数：点坐标列表---图层字符串/nil
;;参 数：---------------------------------------------------------
;;返 回：新建对象的图元名
(defun HT-Make-Line (pts lay / ent)
  (if lay
    (setq lay (cons 8 lay))
  )
  (setq ent
    (vl-remove-if 'null
      (list
        '(0 . "LINE")
        '(100 . "AcDbEntity")
        '(100 . "AcDbLine")
        lay
        (cons 10 (car pts))
        (cons 11 (cadr pts))
      );list
    ) ;vl-remove-if
  )  ;setq
  (if (entmake ent)
    (entlast)
    nil
  )
)