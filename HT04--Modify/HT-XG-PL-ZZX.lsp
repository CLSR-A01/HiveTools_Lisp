;;多段线--圆弧段转直线
(defun HT-XG-PL-ZZX (/ i lw obj par)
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
      (progn
        (setq
          par (vlax-curve-getParamAtPoint (car lw) (vlax-curve-getClosestPointTo (car lw) (cadr lw)))
          i   (fix par)
        )
        (vla-SetBulge (setq obj (vlax-ename->vla-object (car lw))) i 0)
        (vla-Update obj)
      )
      (princ "\n选定对象不是多段线 ")
    ) ;if
  )
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
) ;defun

