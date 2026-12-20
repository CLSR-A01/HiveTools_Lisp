;;获取当前CAD文档的模型空间
(defun HT-Get-ActiveModelSpace nil
  (eval (list 'defun
          'HT-Get-ActiveModelSpace
          'nil
          (vla-get-ModelSpace HT-Get-ActiveDoc)
        )
  )
  (HT-Get-ActiveModelSpace)
)

