;;非正交矩形画法3种
(defun HT-CJ-JX3 (/ dist ent ent2 entobj flag gr grn grp pt1 pt2 pt3 pt4 pt5)
  (vl-load-com)
  (princ ".........动态任意矩形........")
  (if (null htg_doc)(setq htg_doc (vla-get-activedocument (vlax-get-acad-object))))
  (vla-startUndoMark htg_doc)
  (if(setq pt1 (getpoint "\n请输入矩形边第一点："))
    (if(setq pt2 (getpoint pt1 "\n请输入矩形边另一点："))
      (progn
        (entmake (list '(0 . "LINE")(cons 10 pt1)(cons 11 pt2)))
        (setq ent (entlast)
          flag t)
        (princ"\n请拖动鼠标决定矩形大小，任意键确定...")
        (while
          (and
            flag
            (setq gr (grread t 8)
              grn (car gr)
              grp (cadr gr)
            )
          )
          (cond ((= grn 5)
                  (if ent2
                    (vla-delete (vlax-ename->vla-object ent2))
                  )
                  (setq dist (distance (setq pt3 (apply 'vlax-curve-getclosestpointto (list ent grp))) grp))
                  (setq entobj (vla-copy (vlax-ename->vla-object ent)))
                  (vla-move entobj (vlax-3d-point pt3)(vlax-3d-point grp))
                  (setq pt4 (vlax-curve-getstartpoint entobj)
                    pt5 (vlax-curve-getendpoint entobj)
                  )
                  (entmake
                    (append
                      (list
                        '(0 . "LWPOLYLINE")
                        '(100 . "AcDbEntity")
                        '(100 . "AcDbPolyline")
                        '(90 . 5)
                        '(70 . 1)
                      )
                      (mapcar '(lambda(x)(cons 10 x))(list pt1 pt2 pt5 pt4)
                      )
                    )
                  )
                  (setq ent2 (entlast))
                  (vla-delete entobj)
                )
            (t
              (setq flag nil)
              (vla-delete (vlax-ename->vla-object ent))
            )
          )
        )
      )
    )
  )
  (vla-endUndoMark htg_doc)
  (princ)
)




