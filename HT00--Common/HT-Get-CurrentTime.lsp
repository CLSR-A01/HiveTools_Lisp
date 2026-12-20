;;获取当前时间
;;返回"20161129 19:40"
(defun HT-Get-CurrentTime ()
  (menucmd "M=$(edtime,$(getvar,date),YYYYMOD hh:mm)")
)