;;选择集的最小外包框
(defun HT-CJ-SS-BG (/ a htg_bg_off_dis dis flag pt1 pt2 pt3 pt4 pts ss ss1 ssets)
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

  (princ "--选择集的最小外包框")
  (if (setq ss (ssget))
    (progn
      (setq
        pts (HT-Get-9pt-SS ss '(7 1 3 9))
        pt1 (car pts)
        pt2 (cadr pts)
        pt3 (caddr pts)
        pt4 (cadddr pts)
      );setq
      ;边框是否放大
      (setq htg_bg_off_dis (read (HT-Regedit-ReadVar "bg_off_dis")))
      (if (= htg_bg_off_dis nil)
        (setq htg_bg_off_dis 0)
      )
      (princ "\n如需放大外包框请输入偏移距离<")(princ htg_bg_off_dis)(princ ">:")
      (setq dis (getdist))
      (if (= dis nil)
        (setq dis htg_bg_off_dis)
        (setq htg_bg_off_dis dis)
      )
      (HT-Regedit-WriteVar (list (list "bg_off_dis" (vl-princ-to-string htg_bg_off_dis))))
      (if (= dis 0)
        nil
        (setq
          pt1 (list (- (car pt1) dis) (+ (cadr pt1) dis))
          pt2 (list (- (car pt2) dis) (- (cadr pt2) dis))
          pt3 (list (+ (car pt3) dis) (- (cadr pt3) dis))
          pt4 (list (+ (car pt4) dis) (+ (cadr pt4) dis))
        );setq
      );if
      (entmake
        (list
          '(0 . "LWPOLYLINE")
          '(100 . "AcDbEntity")
          '(100 . "AcDbPolyline")
          '(8 . "ZMR_112标注")
          '(90 . 4)
          '(70 . 1)
          (cons 10 pt1)
          (cons 10 pt2)
          (cons 10 pt3)
          (cons 10 pt4)
        )
      );entmake
      (setq ss1 (ssadd))
      (ssadd (entlast) ss1)
    );progn
    (print "未选择对象！")
  ) ;if
  (HT-Highlight-SelectionSet ss1 htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)