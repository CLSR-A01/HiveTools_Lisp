;;将选定的多条线段连接成一条多段线
(defun HT-XG-PL-JOIN (/ jd htg_pl_jd ss)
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

  (princ "--连接多段线")
  (setq htg_pat (getvar "peditaccept"))  ;;获取当前多段线设置的变量值
  (setvar "peditaccept" 1)  ;;直接转换成多段线

  (setq ss (cadr (ssgetfirst)))
  (if (= ss nil)
    (progn
      (princ "\n选择要连接的对象：")
      (setvar "nomutt" 0)
      (setq ss (ssget '((0 . "line,arc,circle,ellipse,*polyline,spline"))))
      (setvar "nomutt" 0)
    )
  );如果有当前选择对象则直接执行后续函数功能
  (sssetfirst nil ss);亮显选择集
  (if ss
    (progn
      (setq htg_pl_jd (read (HT-Regedit-ReadVar "pl_jd")))
      (if (= htg_pl_jd nil)
        (setq htg_pl_jd 0))
      (princ "\n请输入连接精度或直接量取<")(princ htg_pl_jd)(princ ">:")  ;;显示当前默认值并提示用户输入精度
      (setq jd (getdist)) ;;获取连接精度
      (if (= jd nil)
        (setq jd htg_pl_jd)
        (setq htg_pl_jd jd))
      (HT-Regedit-WriteVar (list (list "pl_jd" (vl-princ-to-string htg_pl_jd))))

      (command "_.undo" "be")
      (command "_.pedit" "m" ss "" "j" "j" "b" jd "j" "j" "e" "0" "")
      (command "_.undo" "e")
      (princ)
    )
    (princ "\n未选择对象")
  )
  (setvar "peditaccept" htg_pat)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

