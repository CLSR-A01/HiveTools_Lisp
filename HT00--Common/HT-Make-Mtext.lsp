;;功 能：建立多行文字 (输入参数都不要带组码)
;;参 数：点坐标--字高--对齐方式--旋转角度--第二对齐点--文字内容--图层字符串/nil
;;参 数：---------------------------------------------------------
;;返 回：新建对象的图元名
(defun HT-Make-Mtext (pt txth alignment ang two_ali txt lay / ent)
  (if lay
    (setq lay (cons 8 lay))
  )
  (if alignment
    (setq
      alignment (cons 72 alignment)
      two_ali  (cons 11 two_ali)
    )
    (setq
      alignment nil
      two_ali  nil
    )
  )
  (setq ent
    (vl-remove-if 'null
      (list
        '(0 . "MTEXT")
        '(100 . "AcDbEntity")
        '(100 . "AcDbMText")
        lay
        alignment
        (cons 10 pt)
        two_ali
        (cons 40 txth)
        (cons 50 ang)
        (cons 1 txt)
      );list
    ) ;vl-remove-if
  )  ;setq
  (if (entmake ent)
    (entlast)
    nil
  )
)



