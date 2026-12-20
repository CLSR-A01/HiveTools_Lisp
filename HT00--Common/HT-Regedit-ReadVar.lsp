;;功  能: 从注册表读取全局变量值
;;参  数: 变量名的字符串或字符串列表
;;示  例: (HT-Regedit-ReadVar "mi_hv") (HT-Regedit-ReadVar '("mi_hv" "lay_lst"))
;;返  回: 字符串或字符串表，后续使用时按需转换
(defun HT-Regedit-ReadVar (var_lst / y)
  (if (listp var_lst)
    (mapcar '(lambda (x)(vl-registry-read "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\Variable" x))
      var_lst
    );mapcar
    (if (or (= "nil" (setq y (vl-registry-read "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\Variable" var_lst)))
          (= "NIL" y)
          (= nil y)
        )
      nil
      y
    );if2
  );if1
) ;defun

;;其它返回值
;;命令: (HT-Regedit-ReadVar "aaa")                  返回nil
;;命令: (HT-Regedit-ReadVar '("aaa" "bbb"))         返回(nil nil)
;;命令: (HT-Regedit-ReadVar '("rn" "ck")) 返回("2" "50")
;;命令: (HT-Regedit-ReadVar '("rn" "ck")) 返回("nil" "50")

