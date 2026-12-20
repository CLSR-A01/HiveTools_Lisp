;;;递增复制序号
(defun HT-QT-TXT-XHFZ (/ ent ents n num0 pt0 pt1 ss ssent text xh zf zf0 zfn)
  (setq ents (entsel))
  (setq pt0 (getpoint "\n选择基准点"))
  (setq ent (car ents))
  (setq text (cdr (assoc 1 (entget ent))))

  ;反转字符串
  (setq n 1)
  (setq zf (substr text n 1))
  (repeat (- (strlen text) 1)
    (setq n (1+ n))
    (setq zfn (substr text n 1))
    (setq zf (strcat zfn zf))
  )
  (print zf)

  (setq num0 (atoi zf))
  (print num0)
  (setq num0 (atoi (substr text (- (strlen text) (strlen (itoa num0)) -1) (strlen (itoa num0)))))
  (setq zf0 (substr text 1 (- (strlen text) (strlen (itoa num0)))))
  (setq pt1 (getpoint pt0 "\n选择位置,空格退出"))

  (while pt1
    (command "_.COPY" ent "" pt0 pt1)
    (setq num0 (1+ num0))
    (setq ss (entlast))
    (setq ssent (entget ss))
    (setq xh (strcat zf0 (itoa num0)))
    (setq ssent (subst (cons 1 xh) (assoc 1 ssent) ssent))
    (entmod ssent)
    (setq pt1 (getpoint pt0 "\n选择位置,空格退出"))
  )
  (princ)
)










