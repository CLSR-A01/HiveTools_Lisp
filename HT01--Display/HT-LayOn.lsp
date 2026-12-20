;打开所有图层
(defun HT-LayOn()
  (setvar "CMDECHO" 0)
  (command "_.LAYON")
  (setvar "CMDECHO" 1)
  (princ)
)