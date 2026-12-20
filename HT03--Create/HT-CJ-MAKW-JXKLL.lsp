(defun HT-CJ-MAKW-JXKLL (/ a dis en end_pt1 flag gd gd1 hd l last_ename pt1 pt9 pts htg_roof_eave htg_roof_gd htg_roof_wh s_pt ss ss1 w w_pt1 w_pt10 w_pt2 w_pt3 w_pt4 w_pt7 w_pt8 w_pt9 htg_wall_dis htg_wall_gd htg_wall_hd wh)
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

  (princ "--正交矩形开料，带坡顶画墙料")
  (setq ss (cadr (ssgetfirst)))

  (if (= ss nil)
    (setq ss (ssget))
    (sssetfirst nil ss)
  )
  (setq htg_wall_hd (read (HT-Regedit-ReadVar "wall_hd")))
  (setq htg_wall_gd (read (HT-Regedit-ReadVar "wall_gd")))
  (setq htg_roof_gd (read (HT-Regedit-ReadVar "roof_gd")))
  (setq htg_roof_wh (read (HT-Regedit-ReadVar "roof_wh")))
  (setq htg_roof_eave (read (HT-Regedit-ReadVar "roof_eave")))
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

      (if (= htg_roof_gd nil)
        (setq htg_roof_gd 1000)
      )
      (princ "\n请指定坡瓦净高<")(princ htg_roof_gd)(princ ">:")
      (setq gd1 (getdist))
      (if (= gd1 nil)
        (setq gd1 htg_roof_gd)
        (setq htg_roof_gd gd1)
      )

      (if (= htg_roof_wh nil)
        (setq htg_roof_wh 150)
      )
      (princ "\n请指定坡瓦厚度<")(princ htg_roof_wh)(princ ">:")
      (setq wh (getdist))
      (if (= wh nil)
        (setq wh htg_roof_wh)
        (setq htg_roof_wh wh)
      )

      (if (= htg_roof_eave nil)
        (setq htg_roof_eave 400)
      )
      (princ "\n请指定屋檐伸出墙体的距离<")(princ htg_roof_eave)(princ ">:")
      (setq htg_roof_eave (getdist))
      (if (= htg_roof_eave nil)
        (setq htg_roof_eave htg_roof_eave)
        (setq htg_roof_eave htg_roof_eave)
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
      (HT-Regedit-WriteVar (list (list "roof_gd" (vl-princ-to-string htg_roof_gd))))
      (HT-Regedit-WriteVar (list (list "roof_wh" (vl-princ-to-string htg_roof_wh))))
      (HT-Regedit-WriteVar (list (list "roof_eave" (vl-princ-to-string htg_roof_eave))))
      (HT-Regedit-WriteVar (list (list "wall_dis" (vl-princ-to-string htg_wall_dis))))

      ;;;取矩形长宽值
      (setq s_pt (getpoint "\n指定墙料插入点："))
      (setq en (ssname ss 0))
      (setq
        pts (HT-Get-9pt-Ent en '(1 9))
        pt1 (car pts)
        pt9 (cadr pts)
      )
      (setq L (- (car pt9)(car pt1)))
      (setq w (- (cadr pt9)(cadr pt1)))

      ;;画墙料1、2
      (setq end_pt1 (list (+ (car s_pt) L) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1);画第一块料-正面
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")

      (setq s_pt (list (+ (car s_pt) L dis hd) (cadr s_pt)))
      (setq end_pt1 (list (+ (car s_pt) (- w hd hd)) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1);画第二块料-右面
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
      ;;画墙料1、2结束

      ;;------------------------------------------------------------------------------------------
      ;画侧面料的尖顶

      (setq w_pt1 (list (car s_pt) (cadr end_pt1)))
      (setq w_pt2 (list (+ (car s_pt) (/ (- w hd hd) 2)) (cadr end_pt1)))
      (setq w_pt3 (list (car w_pt2) (+ (cadr w_pt2) gd1)))
      (setq w_pt4 (list (- (car w_pt1) hd)(cadr w_pt1)))
      (command "_.PLINE" w_pt1 w_pt2 w_pt3 w_pt4 "c")
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
      (setq  ss1 (ssadd (entlast) (ssadd)))
      (command "_.MIRROR" ss1 "" w_pt2 w_pt3 "N")
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
      ;画坡顶线
      (setq w_pt8 (list (- (car s_pt) hd htg_roof_eave) (cadr s_pt)))
      (setq w_pt9 (list (- (car w_pt1) hd htg_roof_eave) (cadr w_pt1)))
      (setq w_pt7 (inters w_pt8 w_pt9 w_pt4 w_pt3 nil))
      (setq w_pt10 (list (+ (car w_pt7) w htg_roof_eave htg_roof_eave) (cadr w_pt7)))
      (command "_.PLINE" w_pt7 w_pt3 w_pt10 "")
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_109辅助看线")
      (vla-Offset (vlax-ename->vla-object (entlast)) (- 0 wh)); 向外偏移瓦顶厚度，向外为负
      ;侧面料尖顶结束
      ;;------------------------------------------------------------------------------------------
      ;;画墙料3、4
      (setq s_pt (list (+ (car s_pt) (- w hd hd) dis hd) (cadr s_pt)))
      (setq end_pt1 (list (+ (car s_pt) L) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1);画第三块料-背面
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")

      (setq s_pt (list (+ (car s_pt) L dis hd) (cadr s_pt)))
      (setq end_pt1 (list (+ (car s_pt) (- w hd hd)) (+ (cadr s_pt) gd)))
      (command "_.RECTANG" s_pt end_pt1)  ;画第四块料-左面
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
      ;;画墙料3、4结束
      ;;------------------------------------------------------------------------------------------
      ;画侧面料的尖顶
      (setq w_pt1 (list (car s_pt) (cadr end_pt1)))
      (setq w_pt2 (list (+ (car s_pt) (/ (- w hd hd) 2)) (cadr end_pt1)))
      (setq w_pt3 (list (car w_pt2) (+ (cadr w_pt2) gd1)))
      (setq w_pt4 (list (- (car w_pt1) hd)(cadr w_pt1)))
      (command "_.PLINE" w_pt1 w_pt2 w_pt3 w_pt4 "c")
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
      (setq  ss1 (ssadd (entlast) (ssadd)))
      (command "_.MIRROR" ss1 "" w_pt2 w_pt3 "N")
      (vla-put-Layer (vlax-ename->vla-object (entlast)) "ZMR_007")
      ;侧面料尖顶结束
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