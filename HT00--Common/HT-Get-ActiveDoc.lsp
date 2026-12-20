;;获取当前CAD应用中激活的文档对象
(defun HT-Get-ActiveDoc nil
  (eval (list 'defun
          'HT-Get-ActiveDoc
          'nil
          (vla-get-activedocument (HT-Get-ActiveAcadApp))
        )
  )
  (HT-Get-ActiveDoc)
)