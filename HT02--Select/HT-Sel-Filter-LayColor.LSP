;;功能：根据选定对象的图层和颜色来执行过滤选择(支持多选图层)
(defun HT-Sel-Filter-LayColor (/ ename ent filter_lst i lay lay_col len new_ss ss ss1)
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

  (princ "--指定参照图层及颜色（框选或者交叉选）:")
  (setvar "nomutt" 1)
  (if (setq ss (ssget))
    (progn
      (setq len (sslength ss))
      (setq i 0)
      (setq filter_lst '())
      ;;
      (repeat len
        (setq ename (ssname ss i))
        (setq ent (entget ename))
        (if (setq lay_col (assoc 62 ent))
          nil
          (setq lay_col (cons 62 256))
        )
        (setq lay (list (assoc 8 ent) lay_col))
        (setq filter_lst (cons lay filter_lst));;组合过滤表
        (setq i (1+ i))
      );repeat
      (setq filter_lst (HT-List-RemoveRepeat filter_lst))
      (princ "\n指定过滤范围（框选或者交叉选）:")
      (if (setq ss1 (ssget))
        (progn
          (setvar "nomutt" 0)
          (setq new_ss (ssadd))
          (mapcar '(lambda (x)
                     (setq ent (entget x))
                     (if (setq lay_col (assoc 62 ent))
                       nil
                       (setq lay_col (cons 62 256))
                     )
                     (setq lay (list (assoc 8 ent) lay_col))
                     (if (vl-remove-if-not '(lambda (y) (equal y lay)) filter_lst)
                       (ssadd x new_ss)
                     )
                   );lambda_end
            (HT-SS->List ss1)
          ) ;mapcar
          (sssetfirst nil new_ss)
        );progn
        (princ "\n未指定过滤范围。")
      );if2
    );progn1
  ) ;if1

  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
) ;defun


