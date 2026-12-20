;;显示所有图元对象
(defun HT-LayEntDisplay(/ modelspace obj)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "cmdecho" 1)
    (print msg)
  )

  (setvar "cmdecho" 0)
  (princ "--显示所有图元对象。")
  (if htg_hide_obj_lst
    (progn
      (foreach obj htg_hide_obj_lst
        (if (not (vlax-erased-p obj))
          (vla-put-visible obj :vlax-true)
        )
      )
      (setq htg_hide_obj_lst nil)
    );progn
    (progn
      (setq modelSpace (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))
      (vlax-for obj modelSpace
        (if (not (vlax-erased-p obj))
          (vla-put-visible obj :vlax-true)
        )
      )
    );progn
  )

  (princ "\n所有隐藏对象已被显示。")
  (setq *error* htg-*error*-bak)
  (setvar "cmdecho" 1)
  (princ)
)