;;把选定时间字符串替换为当前时间
(defun HT-QT-TIME-ITT (/ date0)
  (setq date0 (menucmd "M=$(edtime,$(getvar,date),YYYYMOD hh:mm)"))
  (command "_.DDEDIT" pasue date0)
  (princ)
)