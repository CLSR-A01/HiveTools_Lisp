;;图元名转VLA对象名
(defun HT-Get-ObjectFromEname(ename)
  (vlax-ename->vla-object ename)
)

;;VLA对象名转图元名
(defun HT-Get-EnameFromObject(obj)
  (vlax-vla-object->ename obj)
)