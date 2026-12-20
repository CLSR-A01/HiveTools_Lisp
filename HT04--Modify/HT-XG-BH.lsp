;;将选定的多段线做闭合处理
(defun HT-XG-BH (/ a flag ss)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "peditaccept" htg_pat)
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

  (princ "--将选定的多段线做闭合处理")
  (setq ss (cadr (ssgetfirst)))
  (if (= ss nil)
    (progn
      (princ "\n选择要做闭合处理的对象：")
      (setvar "nomutt" 1)
      (setq ss (ssget '((0 . "LINE,ARC,CIRCLE,ELLIPSE,*POLYLINE,SPLINE"))))
      (setvar "nomutt" 0)
    )
  );如果有当前选择对象则直接执行后续函数功能
  (sssetfirst nil ss);亮显选择集
  (setq htg_pat (getvar "peditaccept"))  ;;获取当前多段线设置的变量值
  (setvar "peditaccept" 1)  ;;直接转换成多段线
  (princ "\n选择要闭合的线条")
  (if ss
    (progn
      (command "_.undo" "be")
      (command "_.pedit" "m" ss "" "c" "")
      (command "_.undo" "e")
    )
    (princ "\n未选择对象")
  )
  (HT-Highlight-SelectionSet ss htg_doc)
  (setvar "peditaccept" htg_pat)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)
