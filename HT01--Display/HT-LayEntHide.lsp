;;隐藏选定图元对象
(defun HT-LayEntHide(/ ename i len obj ss)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "cmdecho" 1)
    (print msg)
  )

  (setvar "cmdecho" 0)
  (princ "--隐藏所选图元对象。")
  (setq ss (cadr (ssgetfirst)))
  (if ss
    nil
    (setq ss (ssget))
  )

  (if ss
    (progn
      (setq ss_lst (HT-SS->VlaList ss))
      (foreach obj ss_lst
        (vla-put-visible obj :vlax-false)
      )

      (if htg_hide_obj_lst
        (setq htg_hide_obj_lst (append htg_hide_obj_lst ss_lst))
        (setq htg_hide_obj_lst ss_lst)
      )
      (princ "\n所选图对象均已隐藏。")
    )
    (princ "\n未选择对象！")
  )

  (setvar "cmdecho" 1)
  (setq *error* htg-*error*-bak)
  (princ)
)