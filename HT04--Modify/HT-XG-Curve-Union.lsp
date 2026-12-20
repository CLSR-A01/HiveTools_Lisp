;;需要修改下，把系统变量peditaccept设置为1
;多段线布尔合并后转多段线
(defun HT-XG-Curve-Union (/ a be_lay ename_lst_1 flag last_ename last_ename1 new_en new_en_1 new_en_2 obj ss ss_1 ss_2 ss_lst ss1 ss1_lst ss2 ss3 ss4)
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
  (setq htg_pat (getvar "peditaccept"))
  (setvar "peditaccept" 1)
  (setq last_ename (entlast))
  (princ "--多段线布尔运算--合并")
  (princ "\n选择要合并的对象：")
  (setvar "NOMUTT" 1)
  (if (setq ss (ssget '((0 . "CIRCLE,ELLIPSE,*POLYLINE,SPLINE,REGION"))))
    (progn
      (setq ss_lst (HT-SS->List ss))
      (setq ss_lst (vl-remove-if '(lambda (x)
                                    (cond
                                      ((HT-Get-EntTypeCompare x "LWPOLYLINE")(not (HT-Curve-IsClosed x)))
                                      ((HT-Get-EntTypeCompare x "ELLIPSE") (not (equal (HT-Get-EntDxf x '(41 42)) '(0.0 6.28319) 0.1)))
                                      ((HT-Get-EntTypeCompare x "SPLINE") (not (HT-Curve-IsClosed x)))
                                      (T nil)
                                    )
                                  )
                     ss_lst)
      )
      (setq ss (HT-List->SS ss_lst))
      (setvar "NOMUTT" 0)
      (princ "找到")(princ (sslength ss))(princ "个")
      (setq htg_mspace (vlax-get-property (vlax-get-property (vlax-get-acad-object) 'ActiveDocument) 'Modelspace))
      (setq be_lay (HT-Get-EntDxf (ssname SS 0) 8));取选择集中第一个对象的图层名
      (setq ss_lst (HT-SS->List ss))
      ;;已有面域对象
      (setq ss_1 (vl-remove-if-not '(lambda(x)(= (cdr (assoc '0 (entget x))) "REGION")) ss_lst))
      (if ss_1
        (setq ss_1 (HT-List->SS ss_1))
      )
      ;新建面域对象
      (setq ss_2 (vl-remove-if '(lambda(x)(= (cdr (assoc '0 (entget x))) "REGION")) ss_lst))
      (if ss_2
        (progn
          (setq ss_2 (HT-List->VlaList ss_2))
          (setq new_en (entlast))
          (mapcar
            '(lambda(x / curves)
               (setq curves (vlax-make-safearray vlax-vbObject '(0 . 0)))
               (vlax-safearray-put-element curves 0 x)
               (vla-AddRegion htg_mspace curves)
               (vla-Delete x)
             )
            ss_2
          );mapcar
          (setq new_en (HT-Get-EntAfterObjects new_en)
            ss_2 (HT-List->SS new_en)
          )
        );progn
      );if
      ;;合并选择集
      (cond
        ((and (null ss_1) ss_2) (setq ss1 ss_2))
        ((and (null ss_2) ss_1) (setq ss1 ss_1))
        ((and ss_2 ss_1) (setq ss1 (HT-SS-Union ss_1 ss_2)))
        (t nil)
      );cond
      ;;合并操作
      (if ss1
        (progn
          (setq last_ename1 (entlast))
          (setq ss1_lst (HT-SS->VlaList ss1))
          (mapcar '(lambda(x)(vla-Copy x)) ss1_lst)
          (setq ename_lst_1 (HT-Get-EntAfterObjects last_ename1)
            ss2 (HT-List->SS ename_lst_1)
          );setq
          (vl-cmdf "_.UNION" ss2 "")
          (vl-cmdf "_.ERASE" ss1 "")
          (setq ename_lst_1 (HT-Get-EntAfterObjects last_ename1));setq
          (setq obj (vlax-ename->vla-object (car ename_lst_1)))
          (setq last_ename1 (entlast))
          (vla-Explode obj)
          (vla-Delete obj)
          (setq ename_lst_1 (HT-Get-EntAfterObjects last_ename1))
        )
      );if
      ;;判断炸后对象再次分离，面域和非面域
      (setq new_en_1 (vl-remove-if-not '(lambda (x)(= (cdr (assoc '0 (entget x))) "REGION")) ename_lst_1);面域
        new_en_2 (vl-remove-if '(lambda (x)(= (cdr (assoc '0 (entget x))) "REGION")) ename_lst_1);非面域
      )
      (if new_en_1
        (progn
          (setq last_ename1 (entlast))
          (setq new_en_1 (HT-List->VlaList new_en_1))
          (mapcar '(lambda(x)(vla-Explode x)(vla-Delete x)) new_en_1)
          (setq new_en_1 (HT-Get-EntAfterObjects last_ename1))
          (setq ss4 (HT-List->SS new_en_1))
          (setq new_en_1 (mapcar 'vlax-ename->vla-object new_en_1))
          (mapcar '(lambda(x) (vla-put-Layer x be_lay)) new_en_1)
          (vl-cmdf "_.PEDIT" "m" ss4 "" "j" "0" "")
        )
      );ife1
      (if new_en_2
        (progn
          (setq ss3 (HT-List->SS new_en_2))
          (setq new_en_2 (mapcar 'vlax-ename->vla-object new_en_2))
          (mapcar '(lambda(x) (vla-put-Layer x be_lay)) new_en_2)
          ;;
          (vl-cmdf "_.PEDIT" "m" ss3 "" "j" "0" "")
        )
      );if
    );progn
    (print "未选择对象。")
  ) ;if
  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setvar "peditaccept" htg_pat)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

