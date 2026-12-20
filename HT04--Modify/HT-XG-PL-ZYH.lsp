;;以后修改成过指定点转圆弧
;;多段线--直线段转圆弧
(defun HT-XG-PL-ZYH (/ a1 ent gr i lst lw par pt)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "osmode" htg_os)
    (vla-endundomark htg_doc)
    (setvar "nomutt" 0)
    (setvar "cmdecho" 1)
    (print msg)
  )

  (setvar "cmdecho" 0)
  (if (null htg_doc)(setq htg_doc (vla-get-activedocument (vlax-get-acad-object))))
  (vla-startundomark htg_doc)
  (if (< (setq htg_os (getvar "osmode")) 16384)
    (setvar "osmode" (+ htg_os 16384))
  )
  (while (setq lw (entsel "\n点选要转换的线段区间"))
    (if (and lw (= (cdr (assoc 0 (entget (car lw)))) "LWPOLYLINE"))
      (progn (setq par (vlax-curve-getParamAtPoint (car lw)
                         (vlax-curve-getClosestPointTo (car lw) (cadr lw))
                       ) ;vlax-curve-getParamAtPoint
               a1  (angle (vlax-curve-getPointAtParam (car lw) (fix par))
                     (vlax-curve-getPointAtParam (car lw) (1+ (fix par)))
                   ) ;angle
             ) ;setq
        (princ "\n指定曲率 ")
        (while (and (setq gr (grread 5)) (= (car gr) 5))
          (setq i   0
            lst nil
            ent (entget (car lw))
          ) ;setq
          (while (or (/= (caar ent) 42)
                   (if (< i (fix par))
                     (setq i (1+ i))
                   ) ;if
                 ) ;or
            (setq lst (cons (car ent) lst)
              ent (cdr ent)
            ) ;setq
          ) ;while
          (redraw)
          (grdraw (setq pt (vlax-curve-getPointAtParam
                             (car lw)
                             (fix par)
                           ) ;vlax-curve-getPointAtParam
                  ) ;setq
            (cadr gr)
            6
            1
          ) ;grdraw
          (entmod (append (reverse (cons (cons 42
                                           (/ (sin (/ (- a1 (angle pt (cadr gr))) 2.))
                                             (cos (/ (- a1 (angle pt (cadr gr))) 2.))
                                           )
                                         ) ;cons
                                     lst
                                   ) ;cons
                          ) ;reverse
                    (cdr ent)
                  ) ;append
          ) ;entmod
          (entupd (car lw))
        ) ;while
      ) ;progn
      (princ "\n选定对象不是多段线 ")
    )
  )
  (redraw)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
) ;defun

