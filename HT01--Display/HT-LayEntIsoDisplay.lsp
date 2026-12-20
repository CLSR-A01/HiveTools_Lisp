;;隔离显示选定对象
(defun HT-LayEntIsoDisplay(/ modelspace ss ss_lst)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "cmdecho" 1)
    (print msg)
  )

  (setvar "cmdecho" 0)
  (princ "--隔离显示选定对象。")
  (setq ss (cadr (ssgetfirst)))
  (if ss
    nil
    (setq ss (ssget))
  )
  (if ss
    (progn
      (setq ss_lst (HT-SS->VlaList ss))

      ;; 获取模型空间内所有实体，比(ssget "_X")肉眼可见的快
      (setq modelSpace (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))
      (vlax-for ent modelSpace
        (if (vl-position ent ss_lst)
          nil
          (vla-put-visible ent :vlax-false)
        )
      )
      (princ "\n已隔离显示被选定的对象")
    )
    (princ "\n未选择对象！")
  )
  (setvar "cmdecho" 1)
  (setq *error* htg-*error*-bak)
  (princ)
)