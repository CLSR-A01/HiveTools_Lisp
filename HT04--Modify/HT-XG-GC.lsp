;;改变选定图形对象的特性的颜色为随图层 线型为随层，线宽为随层，
;;改变能用PEDIT编辑的线的PL全局宽度为0
(defun HT-XG-GC (/ lst ss)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "PeditAccept" htg_pat)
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

  (princ "--将选定的图形对象设为颜色随层、线型随层、线宽随层、全局线宽为0")
  (setq htg_pat (getvar "PeditAccept"))
  (setvar "PeditAccept" 1)
  (setq ss (cadr (ssgetfirst)))
  (if ss
    nil
    (setq ss (SSGET '((0 . "LINE,ARC,*POLYLINE"))))
  )
  (setq ss (HT-List->SS (vl-remove-if
                          '(lambda  (x)
                             (= (vla-get-objectname (vlax-ename->vla-object x)) "AcDb3dPolyline"))
                          (HT-SS->list ss))
           )
  );setq
  (setq lst (HT-SS->List ss))
  (command "_.UNDO" "be")
  (if (/= lst nil)
    (progn
      (command "_.UNDO" "be")
      (command "_.CHPROP" ss "" "C" "bylayer" "")
      (command "_.CHPROP" ss "" "lt" "bylayer" "")
      (command "_.CHPROP" ss "" "lw" "bylayer" "")
      (command "_.PEDIT" "m" ss "" "w" "0" "")
      (command "_.UNDO" "E")
    );progn
    (princ "未选择图形对象")
  );if
  (setvar "PeditAccept" htg_pat)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
);defun








