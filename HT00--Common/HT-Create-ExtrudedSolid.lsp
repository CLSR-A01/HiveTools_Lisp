;;创建拉伸对象
;;参数modelSpace  对象所在空间
;;参数obj         要拉伸的对象轮廓 vla对象
;;参数height      拉伸高度
;;参数taperAngle  拉伸角度
(defun HT-Create-ExtrudedSolid (modelSpace obj height taperAngle / curves regionobj solidobj)
  (setq curves (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element curves 0 obj)

  (setq regionObj (vla-AddRegion modelSpace curves))
  (setq solidObj (vla-AddExtrudedSolid modelSpace (vlax-safearray-get-element (vlax-variant-value regionObj) 0) height taperAngle))

  ;;Deltete Region
  (vla-Delete (vlax-safearray-get-element (vlax-variant-value regionObj) 0))
  solidObj
)