;;取当前CAD版本号
(defun HT-Get-CurrentCadVer (/ cadVer i lst path pos)
  (setq lst (HT-StrParse (getenv "ACAD") ";"))
  (setq cadVer nil)
  (setq i 0)
  (while (null cadVer)
    (setq path (nth i lst))
    (cond
      ((setq pos (vl-string-search "autocad" path))(setq cadVer (substr path (1+ pos) 12)))
      ((setq pos (vl-string-search "AutoCAD" path)) (setq cadVer (substr path (1+ pos) 12)))
      (t nil)
    );cond
    (setq i (1+ i))
  );while
  cadVer
)