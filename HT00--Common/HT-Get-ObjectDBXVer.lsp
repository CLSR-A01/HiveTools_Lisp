;;获取当前CAD的ObjectDBX版本号
(defun HT-Get-ObjectDBXVer (/ version)
  (if (>= (setq version (atoi (getvar "acadver"))) 16)
    (strcat "ObjectDBX.AxDbDocument." (itoa version))
  )
)