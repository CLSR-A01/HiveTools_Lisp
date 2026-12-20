;; 以表的形式返回变体数据
(defun HT-Get-VariantToList (value)
  (vlax-safearray->list (vlax-variant-value value))
)