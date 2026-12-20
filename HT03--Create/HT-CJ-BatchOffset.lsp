;;批量偏移，双向偏移
(defun HT-CJ-BatchOffset (/ a closed del dir dis en flag last_ename len lw htg_off_del htg_off_dir htg_off_dis pts ss)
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

  (progn
    (setq htg_off_dir (HT-Regedit-ReadVar "off_dir"))
    (setq htg_off_dis (read (HT-Regedit-ReadVar "off_dis")))
    (setq htg_off_del (HT-Regedit-ReadVar "off_del"))

    (if (= htg_off_dir nil)
      (setq htg_off_dir "W"))
    (princ "\n--批量偏移--[向外偏移W/向内偏移N/双向偏移S]<")(princ htg_off_dir)(princ ">:")  ;;显示默认值
    (initget 6 "W N S")
    (setq dir (getkword))
    (if (= dir nil)
      (setq dir htg_off_dir)
      (setq htg_off_dir dir)
    )
  ) ;progn
  (progn
    (if (= htg_off_dis nil)
      (setq htg_off_dis 1))
    (princ "\n[输入偏移距离]<")(princ htg_off_dis)(princ ">:")  ;;显示默认值
    (initget 6)
    (setq dis (getreal))
    (if (= dis nil)
      (setq dis htg_off_dis)
      (setq htg_off_dis dis)
    )
  ) ;progn
  (progn
    (if (= htg_off_del nil)
      (setq htg_off_del "N"))
    (princ "\n[删除源对象<Y>/不删除源对象<N>]<")(princ htg_off_del)(princ ">:")  ;;显示默认值
    (initget 6 "Y N")
    (setq del (getkword))
    (if (= del nil)
      (setq del htg_off_del)
      (setq htg_off_del del)
    )

    (HT-Regedit-WriteVar (list (list "off_dir" htg_off_dir)))
    (HT-Regedit-WriteVar (list (list "off_dis" (vl-princ-to-string htg_off_dis))))
    (HT-Regedit-WriteVar (list (list "off_del" htg_off_del)))
  ) ;progn
  (setq last_ename (entlast))
  (while (setq ss (ssget '((0 . "LINE,*POLYLINE,ARC,CIRCLE,SPLINE"))))
    (repeat (setq len (sslength ss))
      (setq en (ssname ss (setq len (1- len))))
      (setq lw (car (HT-Pline-ClockWise en)))
      (cond
        ((or (= "ARC" (cdr (assoc 0 (entget en))))
           (= "CIRCLE" (cdr (assoc 0 (entget en))))
         )
          (cond
            ((= dir "W")
              (vla-offset (vlax-ename->vla-object en) dis)
              (vla-put-Color (vlax-ename->vla-object (entlast)) 1)
            );cond1
            ((= dir "N")
              (vla-offset (vlax-ename->vla-object en) (- dis))
              (vla-put-Color (vlax-ename->vla-object (entlast)) 4)
            );cond2
            ((= dir "S")
              (vla-offset (vlax-ename->vla-object en) dis)
              (vla-put-Color (vlax-ename->vla-object (entlast)) 1)
              (vla-offset (vlax-ename->vla-object en) (- dis))
              (vla-put-Color (vlax-ename->vla-object (entlast)) 4)
            );cond3
          );cond
        );cond1
        (t
          (cond
            ((= dir "W")
              (if lw
                (vla-offset (vlax-ename->vla-object en) dis)
                (vla-offset (vlax-ename->vla-object en) (- dis))
              )
              (vla-put-Color (vlax-ename->vla-object (entlast)) 1)
            );cond1
            ((= dir "N")
              (if lw
                (vla-offset (vlax-ename->vla-object en) (- dis))
                (vla-offset (vlax-ename->vla-object en) dis)
              )
              (vla-put-Color (vlax-ename->vla-object (entlast)) 4)
            );cond2
            ((= dir "S")
              (if lw
                (progn
                  (vla-offset (vlax-ename->vla-object en) dis)
                  (vla-put-Color (vlax-ename->vla-object (entlast)) 1)
                  (vla-offset (vlax-ename->vla-object en) (- dis))
                  (vla-put-Color (vlax-ename->vla-object (entlast)) 4)
                )
                (progn
                  (vla-offset (vlax-ename->vla-object en) dis)
                  (vla-put-Color (vlax-ename->vla-object (entlast)) 4)
                  (vla-offset (vlax-ename->vla-object en) (- dis))
                  (vla-put-Color (vlax-ename->vla-object (entlast)) 1)
                )
              );if
            );cond3
          );cond
        );cond2
      );cond
      (if (= del "Y")
        (entdel en)
      )
    );repeat
  ) ;while
  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
);defun