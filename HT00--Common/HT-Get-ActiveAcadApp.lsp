;;获取当前CAD应用
(defun HT-Get-ActiveAcadApp nil
  (eval (list 'defun
          'HT-Get-ActiveAcadApp
          'nil
          (vlax-get-acad-object)
        )
  )
  (HT-Get-ActiveAcadApp)
)