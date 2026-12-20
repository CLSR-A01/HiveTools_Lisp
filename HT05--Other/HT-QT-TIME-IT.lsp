;;插入当前日期及时间
(defun HT-QT-TIME-IT (/ date0 pt0)
  (setq pt0 (getpoint "\n请指定插入位置点:"))
  (if (/= pt0 nil)
    (progn
      (setq date0 (menucmd "M=$(edtime,$(getvar,date),YYYYMOD hh:mm)"))
      (command "_.TEXT" "j" "m" pt0 7.2 0 date0)
      (princ)
    )
    (princ "\n未指定插入位置")
  )
  (princ)
)

