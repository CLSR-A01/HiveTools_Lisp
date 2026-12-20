;;功  能: 向注册表写入全局变量值
;;参  数: 键值对的嵌套列表，值如果是非字符串，必须转为字符串
;;参  数:'(("os"  "nil")("off_dir" "W"))
;;示  例：(HT-Regedit-WriteVar (list (list "ar_num" (itoa ar_num))))
;;返  回:写入成功返回T
(defun HT-Regedit-WriteVar (var_val_lst /)
  (if (listp var_val_lst)
    (mapcar '(lambda (x / y z)
               (setq y (car x))
               (setq z (cadr x))
               (vl-registry-write "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\Variable" y z)
             )
      var_val_lst
    );mapcar
  )
)

