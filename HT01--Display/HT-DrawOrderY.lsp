;;功  能:根据参考文本顺序重新调整目标对象的绘图顺序
;;       文本必须为TEXT对象，分好图层，且从下到上排列
(defun HT-DrawOrderY (/ index lay lst lst1 ss1 ss2 ss3 text_lst)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "osmode" htg_os)
    (vla-endundomark htg_doc)
    (setvar "nomutt" 0)
    (setvar "cmdecho" 1)
    (print msg)
  )

  (setvar "cmdecho" 0)
  (if (null htg_doc)(setq htg_doc (vla-get-activedocument (vlax-get-acad-object))))
  (vla-startundomark htg_doc)
  (if (< (setq htg_os (getvar "osmode")) 16384)
    (setvar "osmode" (+ htg_os 16384))
  )

  (princ "--调整目标对象的绘图顺序-- ")
  (princ "选择参考文本<TEXT对象，分好图层，且从下到上排列>")
  (while (setq ss1 (ssget '((0 . "TEXT"))))
    (setq text_lst (HT-SS->List ss1))
    (princ "\n选择要重绘次序的对象:")
    (setq ss2 (ssget))
    (setq lst  (mapcar '(lambda(x)(HT-Get-EntDxf x '(10 8))) text_lst))
    (setq lst1 (mapcar '(lambda(x)(cadar x)) lst))               ;取Y坐标
    (setq index (vl-sort-i lst1 '<))                             ;取Y坐标排序索引号
    (foreach i index
      (setq lay (cadr (nth i lst)))
      (command "_.SELECT" ss2 "")
      (setq ss3 (ssget "_P" (list (cons 8 lay))))
      (if ss3
        (command "_.DRAWORDER" ss3 "" "F")
      )
    )
    (princ "--已完成重绘")
  )

  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)
;;End of the program