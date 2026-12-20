;;只选标注对象
(defun HT-Sel-Dim (/ ss)
  (setvar "CMDECHO" 0)
  (if (setq ss (ssget '((0 . "DIMENSION"))))
    (sssetfirst nil ss)
  )
  (setvar "CMDECHO" 1)
  (princ)
)