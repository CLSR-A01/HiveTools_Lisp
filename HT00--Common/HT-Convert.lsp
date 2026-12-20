;;; 将点从用户坐标系 (UCS) 转换到世界坐标系 (WCS)
;;; 参数 pt : 三维点表 (x y z)
;;; 返回值 : 对应的 WCS 坐标点表
(defun HT-Convert-UCS->WCS (pt)
  (trans pt 1 0)  ; 1 = 当前 UCS , 0 = WCS
)

;;; 将点从世界坐标系 (WCS) 转换到用户坐标系 (UCS)
;;; 参数 pt : 三维点表 (x y z)
;;; 返回值 : 对应的 UCS 坐标点表
(defun HT-Convert-WCS->UCS (pt)
  (trans pt 0 1)  ; 0 = WCS , 1 = 当前 UCS
)