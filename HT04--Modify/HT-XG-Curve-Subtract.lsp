;多段线布尔差集后转多段线
(defun HT-XG-Curve-Subtract (/ a be_lay bj_ss bj_ss_1 bj_ss_2 bj_ss_lst bj_ss1_lst bj_ss2 ename_lst_1 flag jc_ss jc_ss_1 jc_ss_2 jc_ss_lst jc_ss1_lst jc_ss2 last_ename last_ename1 last_old new_en new_en_1 new_en_2 obj pat ss3 ss4)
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
  (princ "--多段线布尔运算--差集")
  (princ "\n选择差集中的--被减对象:")
  (setvar "NOMUTT" 1)
  (setq bj_ss (ssget '((0 . "CIRCLE,ELLIPSE,*POLYLINE,SPLINE,REGION"))))
  (if bj_ss
    (progn
      (setq bj_ss (HT-SS->List bj_ss))
      (setq bj_ss (vl-remove-if '(lambda (x)
                                   (cond
                                     ((HT-Get-EntTypeCompare x "LWPOLYLINE")(not (HT-Curve-IsClosed x)))
                                     ((HT-Get-EntTypeCompare x "ELLIPSE") (not (equal (HT-Get-EntDxf x '(41 42)) '(0.0 6.28319) 0.1)))
                                     ((HT-Get-EntTypeCompare x "SPLINE") (not (HT-Curve-IsClosed x)))
                                     (T nil)
                                   )
                                 )
                    bj_ss)
      )
      (setq bj_ss (HT-List->SS bj_ss))
      (princ "找到")(princ (sslength bj_ss))(princ "个")
      (princ "\n选择差集中--要减去的对象:")
      (setq jc_ss (ssget '((0 . "CIRCLE,ELLIPSE,*POLYLINE,SPLINE,REGION"))))
      (if jc_ss
        (progn
          (setq jc_ss (HT-SS->List jc_ss))
          (setq jc_ss (vl-remove-if '(lambda (x)
                                       (cond
                                         ((HT-Get-EntTypeCompare x "LWPOLYLINE")(not (HT-Curve-IsClosed x)))
                                         ((HT-Get-EntTypeCompare x "ELLIPSE") (not (equal (HT-Get-EntDxf x '(41 42)) '(0.0 6.28319) 0.1)))
                                         ((HT-Get-EntTypeCompare x "SPLINE") (not (HT-Curve-IsClosed x)))
                                         (T nil)
                                       )
                                     )
                        jc_ss)
          )
          (setq jc_ss (HT-List->SS jc_ss))
          (princ "找到")(princ (sslength jc_ss))(princ "个\n")
          (setvar "NOMUTT" 0)
        )
        (progn
          (print "未选择被减对象！")
          (quit)
        )
      )
    );progn
    (progn
      (print "未选择被减对象！")
      (quit)
    )
  )
   (if (and bj_ss jc_ss)
    (progn
      (setq htg_mspace (vlax-get-property (vlax-get-property (vlax-get-acad-object) 'ActiveDocument) 'Modelspace))
      (setq be_lay (HT-Get-EntDxf (ssname bj_ss 0) 8));取选择集中第一个对象的图层名
      ;;-------------------------------------------------------------------------------------
      ;;-------------------------------------------------------------------------------------
      (setq bj_ss (HT-SS-Subtract bj_ss jc_ss));;去掉可能的相交选择集
      (setq bj_ss_lst (HT-SS->List bj_ss))
      ;已有被减面域对象
      (setq bj_ss_1 (vl-remove-if-not '(lambda(x)(= (cdr (assoc '0 (entget x))) "REGION")) bj_ss_lst))
      (if bj_ss_1
        (setq bj_ss_1 (HT-List->SS bj_ss_1))
      )
      ;新建被减面域对象
      (setq bj_ss_2 (vl-remove-if '(lambda(x)(= (cdr (assoc '0 (entget x))) "REGION")) bj_ss_lst))
      (if bj_ss_2
        (progn
          (setq bj_ss_2 (HT-List->VlaList bj_ss_2))
          (setq new_en (entlast))
          (mapcar
            '(lambda(x / curves)
               (setq curves (vlax-make-safearray vlax-vbObject '(0 . 0)))
               (vlax-safearray-put-element curves 0 x)
               (vla-AddRegion htg_mspace curves)
               (vla-Delete x)
             )
            bj_ss_2
          );mapcar
          (setq new_en (HT-Get-EntAfterObjects new_en)
            bj_ss_2 (HT-List->SS new_en)
          )
        );progn
      );if
      ;;合并被减对象
      (cond
        ((and (null bj_ss_1) bj_ss_2) (setq bj_ss bj_ss_2))
        ((and (null bj_ss_2) bj_ss_1) (setq bj_ss bj_ss_1))
        ((and bj_ss_2 bj_ss_1) (setq bj_ss (HT-SS-Union bj_ss_1 bj_ss_2)))
        (t nil)
      );cond
      ;;-------------------------------------------------------------------------------------
      ;;-------------------------------------------------------------------------------------
      (setq jc_ss_lst (HT-SS->List jc_ss))
      ;已有要减去的面域对象
      (setq jc_ss_1 (vl-remove-if-not '(lambda(x)(= (cdr (assoc '0 (entget x))) "REGION")) jc_ss_lst))
      (if jc_ss_1
        (setq jc_ss_1 (HT-List->SS jc_ss_1))
      )
      ;新建要减去的面域对象
      (setq jc_ss_2 (vl-remove-if '(lambda(x)(= (cdr (assoc '0 (entget x))) "REGION")) jc_ss_lst))
      (if jc_ss_2
        (progn
          (setq jc_ss_2 (HT-List->VlaList jc_ss_2))
          (setq new_en (entlast))
          (mapcar
            '(lambda(x / curves)
               (setq curves (vlax-make-safearray vlax-vbObject '(0 . 0)))
               (vlax-safearray-put-element curves 0 x)
               (vla-AddRegion htg_mspace curves)
               (vla-Delete x)
             )
            jc_ss_2
          );mapcar
          (setq new_en (HT-Get-EntAfterObjects new_en)
            jc_ss_2 (HT-List->SS new_en)
          )
        );progn
      );if
      ;;合并要减去的对象
      (cond
        ((and (null jc_ss_1) jc_ss_2) (setq jc_ss jc_ss_2))
        ((and (null jc_ss_2) jc_ss_1) (setq jc_ss jc_ss_1))
        ((and jc_ss_2 jc_ss_1) (setq jc_ss (HT-SS-Union jc_ss_1 jc_ss_2)))
        (t nil)
      );cond
      ;;合并操作
      (if (and bj_ss jc_ss)
        (progn
          (setq last_ename1 (entlast))
          (setq last_old last_ename1);;这步很关键
          (setq bj_ss1_lst (HT-SS->VlaList bj_ss))
          (mapcar '(lambda(x)(vla-Copy x)) bj_ss1_lst)
          (setq ename_lst_1 (HT-Get-EntAfterObjects last_ename1)
            bj_ss2 (HT-List->SS ename_lst_1)
          );setq
          (setq last_ename1 (entlast))
          (setq jc_ss1_lst (HT-SS->VlaList jc_ss))
          (mapcar '(lambda(x)(vla-Copy x)) jc_ss1_lst)
          (setq ename_lst_1 (HT-Get-EntAfterObjects last_ename1)
            jc_ss2 (HT-List->SS ename_lst_1)
          );setq
          (vl-cmdf "_.SUBTRACT" bj_ss2 "" jc_ss2 "")
          (vl-cmdf "_.ERASE" bj_ss "")
          (vl-cmdf "_.ERASE" jc_ss "")
          (setq ename_lst_1 (HT-Get-EntAfterObjects last_old));;这步很关键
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


