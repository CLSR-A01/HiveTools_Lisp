;;不带坡顶的画墙料命令
(defun HT-CJ-MAKW-JXKL(/ a dis en end_pt1 flag gd hd l last_ename pt1 pt9 pts s_pt ss w htg_wall_dis htg_wall_hd htg_wall_gd)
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

  (princ "--正交矩形开料，不带坡顶画墙料")
  (setq ss (cadr (ssgetfirst)))

  (if (= ss nil)
    (setq ss (ssget))
    (sssetfirst nil ss)
  )
  (setq htg_wall_hd (read (HT-Regedit-ReadVar "wall_hd")))
  (setq htg_wall_gd (read (HT-Regedit-ReadVar "wall_gd")))
  (setq htg_wall_dis (read (HT-Regedit-ReadVar "wall_dis")))
  (setq last_ename (entlast))
  (if ss
    (progn
      (if (= htg_wall_hd nil)
        (setq htg_wall_hd 100)
      )
      (princ "\n请指定料位厚度<")(princ htg_wall_hd)(princ ">:")
      (setq hd (getdist))
      (if (= hd nil)
        (setq hd htg_wall_hd)
        (setq htg_wall_hd hd)
      )

      (if (= htg_wall_gd nil)
        (setq htg_wall_gd 2900)
      )
      (princ "\n请指定主墙体高度值<")(princ htg_wall_gd)(princ ">:")
      (setq gd (getdist))
      (if (= gd nil)
        (setq gd htg_wall_gd)
        (setq htg_wall_gd gd)
      )

      (if (= htg_wall_dis nil)
        (setq htg_wall_dis 400)
      )
      (princ "\n请指定排料间距离<")(princ htg_wall_dis)(princ ">:")
      (setq dis (getdist))
      (if (= dis nil)
        (setq dis htg_wall_dis)
        (setq htg_wall_dis dis)
      )
      (HT-Regedit-WriteVar (list (list "wall_hd" (vl-princ-to-string htg_wall_hd))))
      (HT-Regedit-WriteVar (list (list "wall_gd" (vl-princ-to-string htg_wall_gd))))
      (HT-Regedit-WriteVar (list (list "wall_dis" (vl-princ-to-string htg_wall_dis))))

      (setq s_pt (getpoint "\n指定墙料插入点："))
      (setq en (ssname ss 0))
      (setq pts (HT-Get-9pt-Ent en '(1 9))
        pt1 (car pts)
        pt9 (cadr pts)
      )
      (setq L (- (car pt9)(car pt1)))
      (setq w (- (cadr pt9)(cadr pt1)))



      (setq end_pt1 (list (+ (car s_pt) L) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1);画第一块料-南
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")

      (setq s_pt (list (+ (car s_pt) L dis) (cadr s_pt)))
      (setq end_pt1 (list (+ (car s_pt) (- w hd hd)) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1);画第二块料-东
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")

      (setq s_pt (list (+ (car s_pt) (- w hd hd) dis) (cadr s_pt)))
      (setq end_pt1 (list (+ (car s_pt) L) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1);画第三块料-北
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")

      (setq s_pt (list (+ (car s_pt) L dis) (cadr s_pt)))
      (setq end_pt1 (list (+ (car s_pt) (- w hd hd)) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1)  ;画第四块料-西
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
    );progn
  ) ;if
  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)

)