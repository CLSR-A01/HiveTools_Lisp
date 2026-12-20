;单列等宽-->复制源对象。
(defun HT-CJ-COPY-DLDK (/ a ename1 ent ent_new ent_type flag i len len1 pt1 pt2 sc ss ss1 ssxx vertex_list1 vertex_list2 vertex_list3 x_max x_min x1_max x1_min xx xx1 y_max y_min y1_max y1_min yy yy1)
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

  (princ "--单列等宽-->复制源对象。")
  ;取参照对象图元名及长度

  (if (progn
        (princ "\n选择参照对象：")
        (setvar "NOMUTT" 1)
        (setq ss (ssget))
        (setvar "NOMUTT" 0)
        (if (= ss nil)
          (setq len (getdist "未指定参照对象，请输入参照宽度："))
          ss
        );if
      );progn
    (if (= len nil);如果未指定高度则计算参照物高度
      (progn
        (setq vertex_list1 (HT-Get-9pt-SS ss '(1 7 3)))
        (setq xx (mapcar 'car vertex_list1)
          yy (mapcar 'cadr vertex_list1)
          x_min (car (vl-sort xx '<))
          x_max (car (vl-sort xx '>))
          y_min (car (vl-sort yy '<))
          y_max (car (vl-sort yy '>))
        )
        (setq len (- x_max x_min));取得参照对象的横向总长度
      )
    );if
    (progn
      (alert "未指定宽度或未选择参照对象！")
      (setvar "OSMODE" htg_os)
      (quit)
    );progn
  )

  ;;选取目标对象并修改
  (princ "\n请选择要等宽并复制的对象：")
  (setvar "NOMUTT" 1)
  (setq ss1 (ssget '((0 . "LINE,LWPOLYLINE"))))
  (setvar "NOMUTT" 0)
  ;(vl-cmdf "_.COPY" ss1 "" (list 0 0 0) (list 0 0 0))

  (if (= ss1 nil)
    (progn
      (alert "未选择对象！")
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
        (setq ename1 (ssname SS1 i))

        (setq ent_type (HT-Get-entDxf ename1 0))
        (cond
          ;;修改多段线
          ((equal ent_type "LWPOLYLINE")
            (progn
              (setq vertex_list2 (HT-Get-EntDxf ename1 10))
              (setq xx1 (mapcar 'car vertex_list2)
                yy1 (mapcar 'cadr vertex_list2)
                x1_min (car (vl-sort xx1 '<))
                x1_max (car (vl-sort xx1 '>))
                y1_min (car (vl-sort yy1 '<))
                y1_max (car (vl-sort yy1 '>))
                pt1 (list x1_min y1_min)
              )
              (setq len1 (- x1_max x1_min));取得要修改对象的横向总长度
              (setq sc (/ len len1));取得两者相差的比例值


              ;;计算X向坐标修改后的值
              (setq vertex_list3
                (mapcar
                  '(lambda (pt_list)
                     (if (= x1_min (car pt_list))
                       pt_list
                       (list (+ (* (- (car pt_list) x1_min) sc) x1_min) (cadr pt_list))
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
              (if (/= x_min nil);如果没有选参照物则或x_min为空，则不执行移动
                (progn
                  (setq pt2 (list x_min (cadr pt1)))
                  ;(vl-cmdf "_.move" ssX "" pt1 pt2)
                  ;(foreach jj (HT-SS->List ssX)
                  (vla-Move (vlax-ename->vla-object ename1)
                    (vlax-3D-point pt1)(vlax-3D-point pt2))
                  ;)
                );progn
              );if
            )
          )
          ;;修改多段线
          ((equal ent_type "LINE")
            (progn
              (setq vertex_list2 (HT-Get-EntDxf ename1 '(10 11)))
              (setq xx1 (mapcar 'car vertex_list2)
                yy1 (mapcar 'cadr vertex_list2)
                x1_min (car (vl-sort xx1 '<))
                x1_max (car (vl-sort xx1 '>))
                y1_min (car (vl-sort yy1 '<))
                y1_max (car (vl-sort yy1 '>))
                pt1 (list x1_min y1_min)
              )
              (setq len1 (- x1_max x1_min));取得要修改对象的横向总长度
              (setq sc (/ len len1));取得两者相差的比例值


              ;;计算X向坐标修改后的值
              (setq vertex_list3
                (mapcar
                  '(lambda (pt_list)
                     (if (= x1_min (car pt_list))
                       pt_list
                       (list (+ (* (- (car pt_list) x1_min) sc) x1_min) (cadr pt_list))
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
              (if (/= x_min nil);如果没有选参照物则或x_min为空，则不执行移动
                (progn
                  (setq pt2 (list x_min (cadr pt1)))
                  ;(vl-cmdf "_.move" ssX "" pt1 pt2)
                  ;(foreach jj (HT-SS->List ssX)
                  (vla-Move (vlax-ename->vla-object ename1)
                    (vlax-3D-point pt1)(vlax-3D-point pt2))
                  ;)
                );progn
              );if
            )
          )
          (T nil)
        )
        (setq i (1+ i))
      );repeat
      (sssetfirst nil ssXX)
    );progn
  ) ;if
  (HT-Highlight-SelectionSet ssXX htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)

)
