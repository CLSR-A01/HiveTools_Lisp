;多段线布尔交集后转多段线
(defun HT-XG-Curve-Intersect (/ a bj_lay ename_list flag ins_ss last_ename ls1 ls2 n next_ename nn os reg_ename_list reg_ss reg_ss1 reg_ss2 s1 s2 ss ss_lst ss1 ss2 x_reg_s1 x_reg_s2)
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
  (princ "多段线布尔运算--交集")
  (princ "\n选择要求交集的对象：")
  (setvar "NOMUTT" 1)
  (if (setq ss (ssget '((0 . "CIRCLE,ELLIPSE,*POLYLINE,SPLINE,region"))))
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
      (setq bj_lay (HT-Get-EntDxf (ssname SS 0) 8));取被减选择集中第一个对象的图层名称
      (setq last_ename (entlast))
      (setq ss1 (ssadd))
      (vl-cmdf "_.REGION" ss "")
      (while (setq next_ename (entnext last_ename))
        (ssadd next_ename ss1)
        (setq last_ename next_ename)
      )
      (setq reg_ename_list (HT-SS->List ss1))
      ;----------------------------------------------------------
      ;逐个对选择集内的面域进行两两交集运算
      (setq reg_ss (ssadd))    ;备用面域表
      (setq reg_ss1 (ssadd))  ;备用面域表
      (setq reg_ss2 (ssadd))  ;备用面域表
      (setq ins_ss (ssadd))    ;交集后新图集合
      ;;----------------------------------------------------------
      ;;
      (setq last_ename (entlast))
      (setq ss2 (ssadd))
      ;;
      (setq nn (length reg_ename_list));取表长度以备循环
      (repeat nn   ;;按表长进行循环求值
        (if (> (length reg_ename_list) 1)
          (progn
            (setq s1 (nth 0 reg_ename_list));取表中第一个(或第i个)面域
            (ssadd s1 reg_ss1)
            (setq reg_ename_list (cdr reg_ename_list))

            ;;-----在余表内循环提取面域后与s1求交集运算-------------------------------
            (setq n 0)
            (while (setq s2 (nth n reg_ename_list));;在余表中循环提取面域后与s1求交集
              (ssadd s2 reg_ss2)
              ;;----------------------------------------------------------

              (vl-cmdf "_.copy" reg_ss2 "" '(0 0) "")
              (setq x_reg_s2 (entlast))  ;复制得到新面域
              (vl-cmdf "_.copy" reg_ss1 "" '(0 0) "")
              (setq x_reg_s1 (entlast))  ;复制得到新面域
              ;;----------------------------------------------------------
              (ssadd x_reg_s2 (ssadd x_reg_s1 reg_ss))  ;;把两个新面域加入面域选择集备用

              (setq ls1 (entlast))                    ;;交集前提取图中最后一个图元名以备比较
              (vl-cmdf "_.INTERSECT" reg_ss "")      ;;交集运算
              (setq ls2 (entlast))                   ;;交集后提取图中最后一个图元以备比较。
              (cond
                ((equal ls1 ls2)      ;;如有ls2与ls1相同，则说两面域不相交，有新图刚选择新图，加入ins_ss清单
                  (ssadd ls2 ins_ss)
                  (vl-cmdf "_.EXPLODE" ins_ss))
                (= ls2 nil)
              );cond
              ;;清空选择集以备后序循环使用
              (setq ins_ss (ssadd))
              (setq reg_ss (ssadd))
              (setq reg_ss2 (ssadd))
              (setq n (1+ n))
            );while
          );progn
        );if
        (setq reg_ss1 (ssadd))  ;;清空选择集以备后序循环使用
      );repeat
      ;;----------------------------------------------------------
      (while (setq next_ename (entnext last_ename))
        (setq last_ename next_ename)
        (ssadd next_ename ss2)
      )
      ;刷新图层
      (setq ename_list (mapcar 'vlax-ename->vla-object (HT-SS->List ss2)))
      (mapcar '(lambda(x) (vla-put-Layer x bj_lay)) ename_list)
      ;;
      (vl-cmdf "_.ERASE" ss1 "")
      (vl-cmdf "_.PEDIT" "m" ss2 "" "j" "0" "");;将所有面域对象转成多段
      ;;----------------------------------------------------------

    );progn
    (print "未选择--要做布尔交集的对象")
  ) ;if
  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setvar "peditaccept" htg_pat)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
);defun











