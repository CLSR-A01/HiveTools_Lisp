;;镜像操作
(defun HT-XG-VV (/ a del flag hv hva last_ename htg_mi_del htg_mi_hv htg_mi_hva pt1 pt2 pts ss ss2)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "osmode" htg_os)
    (setvar "grips" 1)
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

  (setq ss (cadr (ssgetfirst)))
  (princ "--镜像操作")
  (if (= ss nil)
    (progn
      (princ "\n选择要镜像的对象:")
      (setq ss (ssget))
      (princ "\n选择参照对象:")
      (setq ss2 (ssget))
    )
    (progn
      (princ "\n选择参照对象:")
      (setq ss2 (ssget))
    )
  )
  (setvar "GRIPS" 0)
  ;;亮显图元
  (sssetfirst nil ss)
  (setq htg_mi_hva (read (HT-Regedit-ReadVar "mi_hva")))
  (setq htg_mi_hv  (read (HT-Regedit-ReadVar "mi_hv")))
  (setq htg_mi_del (HT-Regedit-ReadVar "mi_del"))

  (setq last_ename (entlast))
  ;;镜像方式确定
  (if (/= ss2 nil)
    (progn
      (if (= htg_mi_hva nil)
        (setq htg_mi_hva 1)
      );if
      (princ "**确认镜像方式(1左右镜像，2为上下镜像),默认值为<")(princ htg_mi_hva)(princ ">:")
      (setq hva (getint))
      (if (= hva nil)
        (setq hva htg_mi_hva)
        (setq htg_mi_hva hva)
      );if
    )
    (progn
      (if (= htg_mi_hv nil)
        (setq htg_mi_hv 5)
      );if
      (princ "**确认镜像方式(3为自身左右镜像，4为自身上下镜像, 5为指定镜像线),默认值为<")(princ htg_mi_hv)(princ ">:")
      (setq hv (getint))
      (if (= hv nil)
        (setq hv htg_mi_hv)
        (setq htg_mi_hv hv)
      ) ;if
    )
  )
  ;;源对象是否删除

  (if (= htg_mi_del nil)
    (setq htg_mi_del "N")
  );if
  (initget "Y N")
  (princ "\n**是否删除源对象(Y为删除，N为不删除)，默认值为<")(princ htg_mi_del)(princ ">:")
  (setq del (getkword))
  (if (=  del nil)
    (setq del htg_mi_del)
    (setq htg_mi_del del)
  ) ;if
  (HT-Regedit-WriteVar (list (list "mi_hva" (vl-princ-to-string htg_mi_hva))))
  (HT-Regedit-WriteVar (list (list "mi_hv" (vl-princ-to-string htg_mi_hv))))
  (HT-Regedit-WriteVar (list (list "mi_del" htg_mi_del)))
  (cond
    ((= hva 1)(setq pts (HT-Get-9pt-SS ss2 '(2 8))
                pt1 (car pts)
                pt2 (cadr pts)
              )
    );cond_1
    ((= hva 2)(setq pts (HT-Get-9pt-SS ss2 '(4 6))
                pt1 (car pts)
                pt2 (cadr pts)
              )
    );cond_2
    ((= hv 3)(setq pts (HT-Get-9pt-SS ss '(2 8))
               pt1 (car pts)
               pt2 (cadr pts)
             )
    );cond_3
    ((= hv 4)(setq pts (HT-Get-9pt-SS ss '(4 6))
               pt1 (car pts)
               pt2 (cadr pts)
             )
    );cond_4
    ((= hv 5)  (setq pt1 (getpoint "指定镜像第一点："))
      (setq pt2 (getpoint pt1 "指定镜像第二点："))
    );cond_5
  );cond
  (if (or (= del "y")(= del "Y"))
    (command "_.MIRROR" ss "" pt1 pt2 "y")
    (command "_.MIRROR" ss "" pt1 pt2 "n")
  )
  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (setvar "grips" 1)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)