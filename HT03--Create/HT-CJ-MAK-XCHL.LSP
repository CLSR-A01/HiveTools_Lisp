;;根据选择集总线长度画墙料
(defun HT-CJ-MAK-XCHL (/ en gd i L len LST_LEN pt1 pt2 ss htg_wall_gd)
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

  (princ "--根据选择集总线长度画墙料")
  (if  (setq ss (ssget  '((0 . "LINE,ARC,CIRCLE,ELLIPSE,*POLYLINE,SPLINE"))))
    (progn
      (setq htg_wall_gd (read (HT-Regedit-ReadVar "wall_gd")))
      ;;
      (if (= htg_wall_gd nil)
        (setq htg_wall_gd 2900))
      (princ "\n请输入墙高<")(princ htg_wall_gd)(princ ">:")  ;;显示默认墙高
      (setq gd (getdist))
      (if (= gd nil)
        (setq gd htg_wall_gd)
        (setq htg_wall_gd gd))
      (HT-Regedit-WriteVar (list (list "wall_gd" (vl-princ-to-string htg_wall_gd))))
      ;;
      (setq pt1 (getpoint "请指定墙料插入点："))
      ;;
      (setq LST_LEN '()
        I 0
      )
      ;;逐个统计
      (repeat (sslength ss)
        (setq EN (ssname ss I)
          LEN  (vlax-curve-getdistatparam  EN
                 (vlax-curve-getendparam EN)  )
          LST_LEN (cons LEN LST_LEN)
          I        (1+ I)
        )
      )
      ;;输出
      (setq L (apply '+ LST_LEN))
      (setq pt2 (list (+ (car pt1) L) (+ (cadr pt1) gd)))
      (if (< (setq htg_os (getvar "OSMODE")) 16384)
        (setvar "OSMODE" (+ htg_os 16384))
      );if
      (command "_.RECTANG" pt1 pt2)

    )
  )
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)
