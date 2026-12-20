;;删除多段线上多余的节点
(defun HT-XG-PL-CLEAR (/ ang_d ang1 ang2 b_list closed data en en_data f_list i j l_length last_list m_list mm n new_en_data new_list new_pt_num nn old_pt_num pt_1 pt_2 pt_3 pt_num pt1 pt2 pts ss z)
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

  (princ "--删除多段线上多余的节点")
  (setq ss (ssget  '((0 . "LWPOLYLINE"))));选择多个对象
  (setq l_length 0)
  (repeat (sslength ss)
    (setq i 0
      j 0
      n 0
      z 0
      mm 0
      data (list '(0 0))
      new_list (list '(0 0))
      last_list (list '(0 0))
      m_list (list '(0 0))
    )
    (setq en (ssname ss l_length));获取第“l_length”个对象的对象名
    (setq en_data (entget en));获取对象列表
    (setq old_pt_num (assoc 90 en_data))
    ;;如果两点相同，则删除该对象
    (if (= (cdr old_pt_num) 2)
      (progn
        (setq pts (HT-Get-EntDxf en_data 10))
        (if (equal (car pts) (cadr pts) 0.1)
          (entdel  en)
        )
      )
    )
    ;;大于两点的清理其多余节点
    (if (> (cdr old_pt_num) 2)
      (progn

        (setq b_list (list(car (reverse en_data))));获取对象数据中最后一个列表数据（群码 210）

        ;;;获取新的列表格式为每个节点坐标及40、41、42群码为一个列表，与其他节点的列表合为一个列表
        (while (/= (nth j en_data) nil)
          (if (=(car(nth j en_data)) 10)
            (progn
              (setq data (append (list (list (nth j en_data) (nth (+ j 1) en_data) (nth (+ j 2) en_data) (nth (+ j 3) en_data))) data))
              (setq z (+ z 1))
              (if (= z 1)
                (setq f_list (HT-CarNth j en_data));获取对象数据中第一个节点坐标前的列表数据
              );end if
            );end progn
          );end if
          (setq j (+ j 1))
        );end while
        (setq data (cdr (reverse data)))

        ;;;删除相同点
        (while (/= (nth i data) nil)
          (setq pt1  (cdr (car (nth i data))))
          (if (/= (nth (+ i 1) data) nil)
            (setq pt2  (cdr (car (nth (+ i 1) data))))
            (setq pt2  (cdr (car (nth 0 data))))
          );end if
          (if (or (>= (distance pt1 pt2) 0.1) (/= (cdr (car (reverse (nth i data )))) 0 ))
            (setq new_list (append (list (nth i data )) new_list))
          );end if
          (setq i (+ i 1))
        );end while
        (setq new_list (cdr(reverse new_list)))

        ;;;删除共线点
        (setq closed (HT-Curve-IsClosed en_data))
        (if closed
          ;;闭合多段线
          (while (/= (nth n new_list) nil)

            (setq pt_1 (cdr (car (nth n new_list))))

            (if (/= (nth (+ n 1) new_list) nil)
              (setq pt_2 (cdr (car (nth (+ n 1) new_list))))
              (setq pt_2 (cdr (car (nth 0 new_list))))
            ) ;end if

            (if (/= (nth (+ n 2) new_list) nil)
              (setq pt_3 (cdr (car (nth (+ n 2) new_list))))
              (if (/= (nth (+ n 1) new_list) nil)
                (setq pt_3 (cdr (car (nth 0 new_list))))
                (setq pt_3 (cdr (car (nth 1 new_list))))
              );end if
            ) ;end if

            (setq ang1 (angle pt_1 pt_2))
            (setq ang2 (angle pt_1 pt_3))
            (if (or
                  (equal ang1 ang2 1e-4)
                  (equal (- ang1 pi) ang2 1e-4)
                  (equal (- ang2 pi) ang1 1e-4)
                  (equal (- ang1 (* 2 pi)) ang2 1e-4)
                  (equal (- ang2 (* 2 pi)) ang1 1e-4)
                )
              nil
              (if (/= (nth (+ n 1) new_list) nil)
                (setq last_list (append (list (nth (+ n 1) new_list)) last_list))
                (setq last_list (append (list (nth 0 new_list)) last_list))
              );end if
            ) ;end if
            (setq n (+ n 1))
          );while

          ;;非闭合多段线
          (progn
            (repeat (- (cdr old_pt_num) 2)

              (setq pt_1 (cdr (car (nth n new_list))))

              (if (/= (nth (+ n 1) new_list) nil)
                (setq pt_2 (cdr (car (nth (+ n 1) new_list))))
                (setq pt_2 (cdr (car (nth 0 new_list))))
              ) ;end if

              (if (/= (nth (+ n 2) new_list) nil)
                (setq pt_3 (cdr (car (nth (+ n 2) new_list))))
                (if (/= (nth (+ n 1) new_list) nil)
                  (setq pt_3 (cdr (car (nth 0 new_list))))
                  (setq pt_3 (cdr (car (nth 1 new_list))))
                );end if
              ) ;end if

              (setq ang1 (angle pt_1 pt_2))
              (setq ang2 (angle pt_1 pt_3))
              (if (or
                    (equal ang1 ang2 1e-4)
                    (equal (- ang1 pi) ang2 1e-4)
                    (equal (- ang2 pi) ang1 1e-4)
                    (equal (- ang1 (* 2 pi)) ang2 1e-4)
                    (equal (- ang2 (* 2 pi)) ang1 1e-4)
                  )
                nil
                (if (/= (nth (+ n 1) new_list) nil)
                  (setq last_list (append (list (nth (+ n 1) new_list)) last_list))
                  (setq last_list (append (list (nth 0 new_list)) last_list))
                );end if
              ) ;end if
              (setq n (+ n 1))

            )
            (setq last_list (append (list (last new_list)) last_list))
            (setq last_list (append (list (nth 0 new_list)) last_list))
          );progn
        );if

        (setq last_list (cdr (reverse last_list)))
        (setq last_list (append (list(car (reverse last_list))) (reverse (cdr (reverse last_list)))));获得最终节点列表
        (setq pt_num (length last_list));获取最后节点坐标的个数

        ;;;将各节点与40、41、42合成的列表分开并与其他节点列表合为统一个列表，格式为对象数据的列表格式
        (while (/= (nth mm last_list) nil)
          (setq nn 0)
          (while (/= (nth nn (nth mm last_list)) nil)
            (setq m_list (append (list(nth nn (nth mm last_list))) m_list))
            (setq nn (+ nn 1))
          );end while
          (setq mm (+ mm 1))
        );end while
        (setq m_list (cdr(reverse m_list)))

        ;;;对象更新
        (setq new_en_data (append f_list m_list b_list))
        (setq new_pt_num (cons 90 pt_num))
        (setq new_en_data (subst new_pt_num old_pt_num new_en_data))
        (entmod new_en_data)
        (setq l_length (+ l_length 1))
      );end progn
    );end if
  ) ;end repeat

  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

(defun HT-CarNth (m l)
  ; 表取头,保留表L前面I-1个元素，函数返回新表
  (if (= m (length l))
    l
    (progn
      (setq l (reverse l)
        m (- (length l) m 1)
        l (HT-CdrNth m l)
      )
      (reverse l)
    )
  )
)
(defun HT-CdrNth (m l)
  ; 表取尾,去除表L后面I个元素，函数返回新表
  (repeat (1+ m) (setq l (cdr l)))
)
