;所有图层状态全部设为打开状态
(defun HT-LayAllon()
  (setvar "cmdecho" 0)
  (command "_.undo" "be")
  (command "_.layon");图层打开
  (command "_.layer" "u" "*" "")
  (princ "\n所有图层均已解锁。")
  (command "_.laythw");图层解冻
  (command "_.undo" "e")
  (setvar "cmdecho" 1)
  (princ)
)