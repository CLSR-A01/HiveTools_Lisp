;解锁所有图层
(defun HT-LayUnlockAll()
  (setvar "cmdecho" 0)
  (command "_.layer" "u" "*" "")
  (princ "\n所有图层均已解锁。")
  (setvar "cmdecho" 1)
  (princ)
)