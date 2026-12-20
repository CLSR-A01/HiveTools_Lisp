;;与参照对象竖向等高<可多选参照物，计算总高>-->复制源对象
(defun HT-CJ-COPY-SXDG (/ a ename1 ent ent_new ent_type flag height1 height2 i pt1 pt2 pts sc ss ss1 ssxx vertex_list2 vertex_list3 x1_max x1_min xx1 y_max y_min y1_max y1_min yy1)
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

  (princ "----与参照对象竖向等高<可多选参照物，计算总高>-->移动源对象")
  ;取参照对象图元名及长度
  (if (progn
        (princ "\n选择参照对象：")
        (setvar "NOMUTT" 1)
        (setq ss (ssget))
        (setvar "NOMUTT" 0)
        (if (= ss nil)
          (setq height1 (getdist "未指定参照对象，请输入参照高度："))
          ss
        );if
      );progn
    (if (= height1 nil);如果未指定高度则计算参照物高度
      (progn
        (setq pts (HT-Get-9pt-SS ss '(1 7))
          y_min (car pts)
          y_max (cadr pts)
        )
        (setq height1 (distance y_max y_min));取得参照对象的竖向总高度
      )
    );if
    (progn
      (alert "未指定高度或未选择参照对象！")
      (setvar "OSMODE" htg_os)
      (quit)
    );progn
  );if

  ;;选取目标对象并修改
  (print "请选择要修改的对象：")
  (setq ss1 (ssget '((0 . "LINE,LWPOLYLINE"))))
  (if (= ss1 nil)
    (progn
      (alert "未选择要修改的对象！")
      (setvar "OSMODE" htg_os)
      (quit)
    );progn
    (progn
      (foreach i (HT-SS->List ss1)
        (vla-Copy (vlax-ename->vla-object i))
      )
      (setq i 0)
      (setq ssXX (ssadd))
      (repeat (sslength ss1)
        (setq ename1 (ssname ss1 i))
        (setq pts (HT-Get-9pt-Ent ename1 '(1 7))
          y1_min (car  pts)
          pt1    (car  pts)
          y1_max (cadr pts)
        )
        (setq height2 (distance y1_max y1_min));取得要修改对象的竖向总高度
        (setq sc (/ height1 height2)) ;取得两者相差的比例值

        (setq ent_type (HT-Get-entDxf ename1 0))
        (cond
          ;;修改多段线
          ((equal ent_type "LWPOLYLINE")
            (progn
              (setq vertex_list2 (HT-Get-EntDxf ename1 10))
              (setq xx1 (mapcar 'car  vertex_list2)
                yy1 (mapcar 'cadr vertex_list2)
                x1_min  (car (vl-sort xx1 '<))
                x1_max  (car (vl-sort xx1 '>))
                y1_min  (car (vl-sort yy1 '<))
                y1_max  (car (vl-sort yy1 '>))
              )

              ;;计算y向坐标修改后的值并赋值给新顶点列表
              (setq vertex_list3
                (mapcar
                  '(lambda (pt_list)
                     (if (= y1_min (cadr pt_list))
                       pt_list
                       (list (car pt_list) (+ (* (- (cadr pt_list) y1_min) sc) y1_min))
                     )
                   )
                  vertex_list2)
              )

              ;;修改对象
              (setq ent (entget ename1))
              (foreach n '(10 40 41 42)
                (setq
                  ent (vl-remove-if '(lambda (xx) (= (car xx) n))
                        ent
                      )
                )
              )
              (setq ent_new '())
              (foreach N (reverse vertex_list3)
                (setq ent_new (cons (cons 10 N)  ent_new))
              )
              (setq ent (append ent ent_new))
              (entmod ent)
              ;(setq ssX (ssadd ename1 (ssadd)));添加进选择集以备移动对齐
              (ssadd ename1 ssXX);添加进选择集以备亮显

              ;移动对齐
              (if (/= y_min nil);如果没有选参照物则或y_min为空，则不执行移动
                (progn
                  (setq pt2 (list (car pt1) (cadr y_min)))
                  ;(vl-cmdf "_.move" ssX "" pt1 pt2)
                  ;(foreach j (HT-SS->List ssX)
                  (vla-Move (vlax-ename->vla-object ename1)
                    (vlax-3D-point pt1)(vlax-3D-point pt2))
                  ;)
                );progn
              );if
            )
          )
          ;;修改直线
          ((equal ent_type "LINE")
            (progn
              (setq vertex_list2 (HT-Get-EntDxf ename1 '(10 11)))
              (setq xx1 (mapcar 'car  vertex_list2)
                yy1 (mapcar 'cadr vertex_list2)
                x1_min  (car (vl-sort xx1 '<))
                x1_max  (car (vl-sort xx1 '>))
                y1_min  (car (vl-sort yy1 '<))
                y1_max  (car (vl-sort yy1 '>))
              )

              ;;计算y向坐标修改后的值并赋值给新顶点列表
              (setq vertex_list3
                (mapcar
                  '(lambda (pt_list)
                     (if (= y1_min (cadr pt_list))
                       pt_list
                       (list (car pt_list) (+ (* (- (cadr pt_list) y1_min) sc) y1_min))
                     )
                   )
                  vertex_list2)
              )

              ;;修改对象
              ;;取原始组码值
              (setq ent (entget ename1))
              (foreach n '(10 11)
                (setq
                  ent (vl-remove-if '(lambda (xx) (= (car xx) n))
                        ent
                      )
                )
              )
              ;;添加组码
              (setq ent_new
                (list
                  (cons 10 (car vertex_list3))
                  (cons 11 (cadr vertex_list3))
                )
              )
              ;;合并及修改实体表
              (setq ent (append ent ent_new))
              (entmod ent)
              ;(setq ssX (ssadd ename1 (ssadd)));添加进选择集以备移动对齐
              (ssadd ename1 ssXX);添加进选择集以备亮显

              ;移动对齐
              (if (/= y_min nil);如果没有选参照物则或y_min为空，则不执行移动
                (progn
                  (setq pt2 (list (car pt1) (cadr y_min)))
                  ;(vl-cmdf "_.move" ssX "" pt1 pt2)
                  ;(foreach j (HT-SS->List ssX)
                    (vla-Move (vlax-ename->vla-object ename1)
                      (vlax-3D-point pt1)(vlax-3D-point pt2))
                  ;)
                );progn
              );if
            )
          )
          (T nil)
        );cond

        (setq i (1+ i))
      );repeat
    );progn
  ) ;if
  (HT-Highlight-SelectionSet ssXX htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)

);defun
