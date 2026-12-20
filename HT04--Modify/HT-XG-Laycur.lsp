;;将选定对象的图层变更为当前图层
(defun HT-XG-Laycur (/ ss)
  ;;system variable setting
  (setvar "cmdecho" 0)
  (setq ss (cadr (ssgetfirst)))
  (command "_.undo" "be")
  ;;--------------------------------------
  (princ "\n--将选定对象变更到当前图层")
  (if (null ss)
    (setq ss (ssget))
  )
  (command "_.laycur" ss "")
  ;;--------------------------------------
  (command "_.undo" "e")
  (setvar "cmdecho" 1)
  (princ)
)
