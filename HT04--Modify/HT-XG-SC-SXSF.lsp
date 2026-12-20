;;功  能:选择集与参照对象等高或等宽
(defun HT-XG-SC-SXSF (/ a aa base_x base_y ename1 ent ent_end ent_mod ent_new ent_start ent_type flag height1 height2 sc i kd1 kd2 n new_ent_mod pts htg_sc_dir scDir ss ss1 ssx ssxx tu vertex_list2 vertex_list3 width1 width2)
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

  (princ "----与参照对象等高或等宽")
  (setq ss1 (cadr (ssgetfirst)))
  (if (= ss1 nil)
    (progn
      (princ "\n选择要修改的对象：")
      (setvar "NOMUTT" 1)
      (setq ss1 (ssget '((0 . "TEXT,LINE,LWPOLYLINE"))))
      (setvar "NOMUTT" 0)
    )
    (sssetfirst nil ss1)
  )
  (if (null ss1)
    (progn
      (alert "未选择对象")
      (setvar "OSMODE" htg_os)
      (quit)
    )
  )
  ;确定缩放方向
  (setq htg_sc_dir (read (HT-Regedit-ReadVar "sc_dir")))

  (if (null htg_sc_dir)
    (setq htg_sc_dir 1)
  )
  (princ "\n确定缩放方向（1为横向，2为竖向）--<")(princ htg_sc_dir)(princ ">:")
  (initget 4)
  (setq scDir (getint))
  (if (null scDir)
    (setq scDir htg_sc_dir)
    (setq htg_sc_dir scDir)
  )
  (HT-Regedit-WriteVar (list (list "sc_dir" (vl-princ-to-string htg_sc_dir))))

  ;取参照对象总宽或总高
  (progn
    (princ "\n请选择参照对象(或者空格后指定宽度或高度)：")
    (setvar "NOMUTT" 1)
    (setq ss (ssget))
    (setvar "NOMUTT" 0)
    (if ss
      (setq pts (HT-Get-9pt-SS ss '(1 7 3))
        height1 (distance (car pts) (cadr  pts))
        width1  (distance (car pts) (caddr pts))
      );取得参照对象的竖向总高度以及横向总宽度
      (progn
        (setvar "OSMODE" htg_os)
        (setq height1 (getdist "\n未指定参照对象，请输入参照宽度或高度："))
        (setq width1 height1)
        (if (< (setq htg_os (getvar "OSMODE")) 16384)
          (setvar "OSMODE" (+ htg_os 16384))
        );if
      );progn
    );if
  );progn
  ;;如果没有参照高度就退出
  (if (null height1)
    (progn
      (alert "未指定宽度、高度或未选择参照对象！")
      (setvar "OSMODE" htg_os)
      (quit)
    );progn
  );if

  (cond
    ;cond_1 横向缩放
    ((= scDir 1)
      ;;修改对象
      (setq base_x (car (HT-Get-9pt-SS ss1 1)));取修改选择集基点X坐标值
      (setq pts (HT-Get-9pt-SS ss1 '(1 3))
        width2 (distance (car pts) (cadr pts))
      );取得要修改对象的竖向总高度
      (setq sc (/ width1 width2));取比例值
      (setq i 0)
      (setq ssXX (ssadd))
      (repeat (sslength ss1)
        (setq ename1 (ssname ss1 i))
        (setq ent (entget ename1))
        (setq ent_type (HT-Get-entDxf ent 0))
        (cond
          ;;修改多段线
          ((equal ent_type "LWPOLYLINE")
            (progn
              (setq
                ent_start (vl-remove-if     '(lambda(x)(member (car x) '(10 40 41 42 210))) ent)
                ent_mod   (vl-remove-if-not '(lambda(x)(member (car x) '(10 40 41 42)))     ent)
                ent_end   (assoc 210 ent)
              );setq
              (setq
                pts (vl-remove-if-not '(lambda (x) (= (car x) 10)) ent_mod)
                kd1 (vl-remove-if-not '(lambda (x) (= (car x) 40)) ent_mod)
                kd2 (vl-remove-if-not '(lambda (x) (= (car x) 41)) ent_mod)
                tu  (vl-remove-if-not '(lambda (x) (= (car x) 42)) ent_mod)
              );setq
              (setq vertex_list2 (mapcar 'cdr pts));去掉组码10

              ;;计算x向坐标修改后的值并赋值给新顶点列表
              (setq vertex_list3
                (mapcar
                  '(lambda (x)
                     (list '10 (+ (* (- (car x) base_x) sc) base_x) (cadr x))
                   )
                  vertex_list2
                )
              )
              ;;重组实体表
              (setq n 0
                new_ent_mod '()
              );setq
              (repeat (length vertex_list3)
                (setq
                  aa (list (nth n vertex_list3) (nth n kd1)(nth n kd2)(nth n tu))
                  new_ent_mod (append new_ent_mod aa)
                  n (1+ n)
                );setq
              ) ;repeat
              (setq ent (append ent_start new_ent_mod (list ent_end)))
              (entmod ent)
              (ssadd ename1 ssXX)
            )
          )
          ;;修改直线
          ((equal ent_type "LINE")
            (progn
              (setq
                ent_start (vl-remove-if     '(lambda(x)(member (car x) '(10 11 210))) ent)
                ent_mod   (vl-remove-if-not '(lambda(x)(member (car x) '(10 11)))     ent)
                ent_end   (assoc 210 ent)
              );setq
              (setq vertex_list2 (mapcar 'cdr ent_mod));去掉组码10/11

              ;;计算x向坐标修改后的值并赋值给新顶点列表
              (setq new_ent_mod
                (list
                  (list '10 (+ (* (- (caar  vertex_list2) base_x) sc) base_x) (cadar  vertex_list2))
                  (list '11 (+ (* (- (caadr vertex_list2) base_x) sc) base_x) (cadadr vertex_list2))
                )
              )
              (setq ent (append ent_start new_ent_mod (list ent_end)))
              (entmod ent)
              (ssadd ename1 ssXX)
            )
          )

          ;;修改文字
          ((equal ent_type "TEXT")
            (progn

              (setq pts (list (HT-Get-EntDxf ent '10)))
              (if (= 4 (HT-Get-EntDxf ent '72))
                (progn
                  (setq pts (list (HT-Get-EntDxf ent '11)))
                  (foreach modify pts
                    (setq ent (subst (list 11 (+ (* (- (car modify) base_x) sc) base_x) (cadr  modify)) (cons 11 modify) ent))
                  )

                )
                (foreach modify pts
                  (setq ent (subst (list 10 (+ (* (- (car modify) base_x) sc) base_x) (cadr  modify)) (cons 10 modify) ent))
                )
              )
              (entmod ent)
              (ssadd ename1 ssXX)
            )
          )
          (T nil)
        )
        (setq i (1+ i))
      );repeat
    );cond_1_end

    ;cond_2 竖向缩放
    ((= scDir 2)
      ;;修改对象
      (setq base_y (cadr (HT-Get-9pt-SS ss1 1)));取修改选择集基点Y坐标值
      (setq pts (HT-Get-9pt-SS ss1 '(1 7))
        height2 (distance (car pts) (cadr pts))
      );取得要修改对象的竖向总高度
      (setq sc (/ height1 height2));取比例值
      (setq i 0)
      (setq ssXX (ssadd))
      (repeat (sslength ss1)
        (setq ename1 (ssname ss1 i))
        (setq ent (entget ename1))
        (setq ent_type (HT-Get-entDxf ent 0))
        (cond
          ;;修改多段线
          ((equal ent_type "LWPOLYLINE")
            (progn
              (setq
                ent_start (vl-remove-if     '(lambda(x)(member (car x) '(10 40 41 42 210))) ent)
                ent_mod   (vl-remove-if-not '(lambda(x)(member (car x) '(10 40 41 42)))     ent)
                ent_end   (assoc 210 ent)
              );setq
              (setq
                pts (vl-remove-if-not '(lambda (x) (= (car x) 10)) ent_mod)
                kd1 (vl-remove-if-not '(lambda (x) (= (car x) 40)) ent_mod)
                kd2 (vl-remove-if-not '(lambda (x) (= (car x) 41)) ent_mod)
                tu  (vl-remove-if-not '(lambda (x) (= (car x) 42)) ent_mod)
              );setq
              (setq vertex_list2 (mapcar 'cdr pts));去掉组码10

              ;;计算y向坐标修改后的值并赋值给新顶点列表
              (setq vertex_list3
                (mapcar
                  '(lambda (x)
                     (list '10 (car x)(+ (* (- (cadr x) base_y) sc) base_y))
                   )
                  vertex_list2
                )
              )
              ;;重组实体表
              (setq n 0
                new_ent_mod '()
              );setq
              (repeat (length vertex_list3)
                (setq
                  aa (list (nth n vertex_list3) (nth n kd1)(nth n kd2)(nth n tu))
                  new_ent_mod (append new_ent_mod aa)
                  n (1+ n)
                );setq
              );repeat
              (setq ent (append ent_start new_ent_mod (list ent_end)))
              (entmod ent)
              (ssadd ename1 ssXX)
            )
          )
          ;;修改直线
          ((equal ent_type "LINE")
            (progn
              (setq
                ent_start (vl-remove-if     '(lambda(x)(member (car x) '(10 11 210))) ent)
                ent_mod   (vl-remove-if-not '(lambda(x)(member (car x) '(10 11)))     ent)
                ent_end   (assoc 210 ent)
              );setq
              (setq vertex_list2 (mapcar 'cdr ent_mod));去掉组码10/11

              ;;计算y向坐标修改后的值并赋值给新顶点列表
              (setq new_ent_mod
                (list
                  (list '10 (caar  vertex_list2) (+ (* (- (cadar  vertex_list2) base_y) sc) base_y))
                  (list '11 (caadr vertex_list2) (+ (* (- (cadadr vertex_list2) base_y) sc) base_y))
                )
              )
              (setq ent (append ent_start new_ent_mod (list ent_end)))
              (entmod ent)
              (ssadd ename1 ssXX)
            )
          )

          ;;修改文字
          ((equal ent_type "TEXT")
            (progn

              (setq pts (list (HT-Get-EntDxf ent '10)))
              (if (= 4 (HT-Get-EntDxf ent '72))
                (progn
                  (setq pts (list (HT-Get-EntDxf ent '11)))
                  (foreach modify pts
                    (setq ent (subst (list 11 (car modify)  (+ (* (- (cadr  modify) base_y) sc) base_y)) (cons 11 modify) ent))
                  )

                )
                (foreach modify pts
                  (setq ent (subst (list 10 (car modify)  (+ (* (- (cadr  modify) base_y) sc) base_y)) (cons 10 modify) ent))
                )
              )
              (entmod ent)
              (ssadd ename1 ssXX)
            )
          )
          (T nil)
        )
        (setq i (1+ i))
      );repeat
    );cond_2_end
    (t nil)
  )
  (HT-Highlight-SelectionSet ssXX htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)

)
;;End of the program