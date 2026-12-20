;;反解析字符串列表为字符串
;;(HT-StrUnParse '("我们" "他们") "/") 返回: ("我们/他们")
(defun HT-StrUnParse (str_lst separator / return)
  (setq return "")
  (foreach str str_lst
    (setq return (strcat return separator str))
  )
  (substr return 2)
)