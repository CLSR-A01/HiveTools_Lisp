;;选定对象批量单个旋正
(defun HT-XG-SS-RRF (/ pt1 pt2 en ent i ss ss1 vt_lst)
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

  (princ "--选定对象批量单个旋正")
  (setq ss (ssget '((0 . "LWPOLYLINE"))))
  (if ss
    (progn
      (setq i 0)
      (while (setq en (ssname ss i))
        (setq ent (vl-remove-if-not '(lambda(x)(= (car x) 10)) (entget en)));setq
        (setq vt_lst (mapcar '(lambda(x)(cdr x)) ent ));去掉组码10后赋值
        (setq pt1 (car vt_lst));取墙料第1点坐标
        (setq pt2 (cadr vt_lst));取墙料第4点坐标
        (if (> (car pt1)(car pt2))
          (progn
            (setq pt1 (cadr vt_lst))
            (setq pt2 (car vt_lst))
          )
        );if 判断第1点是否在第4点的左边，如果不是旋转点互换
        (setq ss1 (ssadd en))
        (command "_.rotate" ss1 "" pt1  "r" pt1 pt2 0)
        (setq ss1 nil)
        (setq i (1+ i))
      );while
    );progn
    (print "未选择对象！")
  );if
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)