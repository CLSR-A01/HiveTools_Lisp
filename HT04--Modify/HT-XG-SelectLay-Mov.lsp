;以参照对象的图层进行过滤选择并执行移动命令
(defun HT-XG-SelectLay-Mov (/ ename i lay_lst lay_name len ss ss1)
  (setvar "cmdecho" 0)
  (command "_.undo" "be")
  (princ "请选择参照图层：")
  (setq ss (ssget))
  (if ss
    (progn
      (setq len (sslength ss))
      (setq i 0)
      (setq lay_lst '())
      (repeat len
        (setq ename (ssname ss i))
        (setq lay_name (cdr (assoc 8 (entget ename))))
        (setq lay_lst (cons (strcat "," lay_name) lay_lst))
        (setq i (1+ i))
      ) ;repeat
      (setq lay_lst (apply 'strcat (HT-List-RemoveRepeat lay_lst)))
      (setq lay_lst (vl-string-subst "`#" "#" lay_lst))
      (setq lay_lst (vl-string-subst "`@" "@" lay_lst))
      (princ "请选择要移动的对象：")
      (setq ss1 (ssget (list (cons 8 lay_lst))))
      (if ss1
        (progn
          (princ "请指定移动起点和目标点：")
          (vl-cmdf "_.move" ss1 "" pause pause)
        )
      )
    )
  )
  (command "_.undo" "e")
  (setvar "cmdecho" 1)
  (princ)
)

