;;选择集并集
;;两选择集都不能为空
(defun HT-SS-Union (ss1 ss2 / ht_light ss3)
  (setq ht_light (getvar "highlight"))
  (setvar "highlight" 0)
  (command "_.SELECT" ss1 ss2 "")
  (setq ss3 (ssget "_P"))
  (setvar "highlight" ht_light)
  ss3
)


;;选择集差集
;;两选择集都不能为空
(defun HT-SS-Subtract (ss1 ss2 / ht_light ss3)
  (setq ht_light (getvar"highlight"))
  (setvar "highlight" 0)
  (command "_.SELECT" ss1 "r" ss2 "")
  (setq ss3 (ssget "_P"))
  (setvar "highlight" ht_light)
  ss3
)


;;选择集交集
;;两选择集都不能为空
(defun HT-SS-Intersect (ss1 ss2 / ht_light ss3)
  (setq ht_light (getvar"highlight"))
  (setvar "highlight" 0)
  (command "_.SELECT" ss1 "r" ss2 "")
  (command "_.SELECT" ss1 "r" "p" "")
  (setq ss3 (ssget "_P"))
  (setvar "highlight" ht_light)
  ss3
)


;;选择集非交集
;;两选择集都不能为空
(defun HT-SS-NotIntersect (ss1 ss2 / ss3)
  (command "_.SELECT" ss1 "R" ss2 "")
  (command "_.SELECT" ss2 "R" ss1" a" "p" "")
  (setq ss3 (ssget "_P"))
  ss3
)
