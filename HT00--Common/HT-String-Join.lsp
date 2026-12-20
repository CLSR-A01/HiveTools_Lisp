;;功  能:字符串连接
;;返  回:(HT-String-Join '("12" "34" "56") "_")  返回"12_34_56"
(defun HT-String-Join (str_lst separator)
  (vl-string-trim "()" (vl-string-translate " " separator (vl-princ-to-string str_lst)))
)
