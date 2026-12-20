;;功  能：判断图元类型
;;参  数：图元名/dxfent
;;参  数：类型名称"LINE","CIRCLE"等
;;返  回：相同则-->返回图元类型的字符串，否则返回nil。
(defun HT-Get-EntTypeCompare (ename isType / typ1)
  (if (listp ename)
    (setq typ1 (cdr (assoc 0 ename)))
    (setq typ1 (cdr (assoc 0 (entget ename))))
  )
  (if (wcmatch typ1 (strcase isType))
    (eval typ1)
    nil
  );if
)
