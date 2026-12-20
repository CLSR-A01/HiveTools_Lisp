(defun HT-CJ-RepeatOffset ()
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

  ;;--------------------------------------
  (HT-Form3-Load)
  ;;--------------------------------------

  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

(defun HT-Form3-Load(/ dcl_file dcl_id dialog_return key keys)
  (setq dcl_id (load_dialog (setq dcl_file (HT-Write-Dcl-Form3))));对话框加载
  (vl-file-delete dcl_file);加载后删除DCL文件
  (setq dialog_return 2)
  (while (> dialog_return 1) ;循环控制对话框是否结束
    (new_dialog "ht_cj_repeatoffset" dcl_id);建立窗体
    ;-->-->-对话框初始化->-->--
    (setq keys '("ht-repoff-pyjl" "ht-repoff-pycs" "ht-repoff-xw" "ht-repoff-xl" "ht-repoff-sx" "ht-repoff-xd" "ht-repoff-jd" "ht-repoff-del" "accept" "cancel"));全部控件名称列表
    (progn ;;首次启动初始化
      (setq htg_repoff_pyjl (HT-Regedit-ReadVar "repoff_pyjl"))
      (setq htg_repoff_pycs (HT-Regedit-ReadVar "repoff_pycs"))
      (setq htg_repoff_dir  (HT-Regedit-ReadVar "repoff_dir"))
      (setq htg_repoff_pyms (HT-Regedit-ReadVar "repoff_pyms"))
      (setq htg_repoff_del  (HT-Regedit-ReadVar "repoff_del"))
      (if (null htg_repoff_pyjl)
        (set_tile "ht-repoff-pyjl" "-10,5,20,30") ;;偏移距离
        (set_tile "ht-repoff-pyjl" (eval 'htg_repoff_pyjl))
      )
      (if (null htg_repoff_pycs)
        (set_tile "ht-repoff-pycs" "1,2,3,1") ;;偏移次数
        (set_tile "ht-repoff-pycs" (eval 'htg_repoff_pycs))
      )
      (if (null htg_repoff_dir)
        (set_tile "ht-repoff-xw" "1") ;;偏移方向
        (cond
          ((= htg_repoff_dir "W") (set_tile "ht-repoff-xw" "1"))
          ((= htg_repoff_dir "N") (set_tile "ht-repoff-xl" "1"))
          ((= htg_repoff_dir "S") (set_tile "ht-repoff-sx" "1"))
        )
      )
      (if (null htg_repoff_pyms)
        (set_tile "ht-repoff-xd" "1") ;;偏移模式
        (cond
          ((= htg_repoff_pyms "X") (set_tile "ht-repoff-xd" "1"))
          ((= htg_repoff_pyms "J") (set_tile "ht-repoff-jd" "1"))
        )
      )
      (if (null htg_repoff_del)
        (set_tile "ht-repoff-del" "0") ;;是否删除源对象
        (cond
          ((= htg_repoff_del "Y") (set_tile "ht-repoff-del" "1"))
          ((= htg_repoff_del "N") (set_tile "ht-repoff-del" "0"))
        )
      )
    );progn
    (foreach key keys;全部控件的初始化
      ;(if
      ;(eval (read (strcat key "_bak")))
      ;(set_tile key (eval (read (strcat key "_bak"))))
      ;);控件内容----因为每次都读取注册表，所以无需备份代码了
      (action_tile key "(HT-Action-Form3-Keys $key $value)");点击动作
    ) ;foreach
    ;--<--<-对话框初始化完成-<--<--
    (setq dialog_return (start_dialog)) ;显示对话框并将控制权交给对话框
  );while
  (unload_dialog dcl_id) ;退出时卸载对话框
  (if (= dialog_return 1)
    (HT-CJ-RepeatOffsetMaster)
  )
);;对话框主程序

(defun HT-Action-Form3-Keys (key value) ;全部控件的点击动作触发
  (cond
    ((= key "accept") (HT-Get-Form3-Data) (done_dialog 1))
    ((= key "cancel") (done_dialog 0))
  )
)

(defun HT-Get-Form3-Data(/ key htg_repoff_del htg_repoff_dir htg_repoff_pycs htg_repoff_pyjl htg_repoff_pyms);;当前控件值备份用于下次初始化，并将变量值赋予主程序对应的变量
  ;(foreach key keys
  ;  (set (read (strcat key "_bak")) (get_tile key))
  ;)----因为每次都读取注册表，所以无需备份代码了
  (progn
    (setq htg_repoff_pyjl (read (vl-string-translate "," " " (strcat "(" (get_tile "ht-repoff-pyjl") ")"))));;将字符串组合成带括号的字符串，然后用read读取成表
    (setq htg_repoff_pycs (read (vl-string-translate "," " " (strcat "(" (get_tile "ht-repoff-pycs") ")"))));;将字符串组合成带括号的字符串，然后用read读取成表
    (cond
      ((= (get_tile "ht-repoff-xw") "1") (setq htg_repoff_dir "W"))
      ((= (get_tile "ht-repoff-xl") "1") (setq htg_repoff_dir "N"))
      ((= (get_tile "ht-repoff-sx") "1") (setq htg_repoff_dir "S"))
      (T NIL)
    )
    (cond
      ((= (get_tile "ht-repoff-xd") "1") (setq htg_repoff_pyms "X"))
      ((= (get_tile "ht-repoff-jd") "1") (setq htg_repoff_pyms "J"))
      (T NIL)
    )
    (cond
      ((= (get_tile "ht-repoff-del") "1") (setq htg_repoff_del "Y"))
      ((= (get_tile "ht-repoff-del") "0") (setq htg_repoff_del "N"))
      (T NIL)
    )
    (HT-Regedit-WriteVar (list (list "repoff_pyjl" (get_tile "ht-repoff-pyjl"))))
    (HT-Regedit-WriteVar (list (list "repoff_pycs" (get_tile "ht-repoff-pycs"))))
    (HT-Regedit-WriteVar (list (list "repoff_dir"  htg_repoff_dir)))
    (HT-Regedit-WriteVar (list (list "repoff_pyms" htg_repoff_pyms)))
    (HT-Regedit-WriteVar (list (list "repoff_del"  htg_repoff_del)))
  )
)

;;临时生成Dcl文件 返回文件名
(defun HT-Write-Dcl-Form3 (/ aaa dcl_file file str str_list str_list1 str1)
  (setq dcl_file (vl-filename-mktemp nil nil ".Dcl"))
  (setq file (open dcl_file "w"))
  ;(foreach str str_list1
  (foreach str '(
                  "ht_cj_repeatoffset : dialog {"
                  "  label = \"多重偏移\";"
                  "  initial_focus= \"ok\";"
                  "  : boxed_column {"
                  "    label = \"参数\";"
                  "    fixed_width = true;"
                  "    width = 55;"
                  "    alignment = centered;"
                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-repoff-pyjl\";"
                  "      label = \"偏移距离\";"
                  "      edit_width = 40;"
                  "    }"
                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-repoff-pycs\";"
                  "      label = \"偏移次数\";"
                  "      edit_width = 40;"
                  "    }"
                  "    spacer_1; //空行"
                  "    : text {"
                  "      alignment = left;"
                  "      label = \"          1、数值用“,”分隔，距离与次数对应\";          "
                  "    }    "
                  "    : text {"
                  "      alignment = left;"
                  "      label = \"          2、负数为指定方向的反方向\";          "
                  "    }               "
                  "  }              "
                  "  : boxed_column {"
                  "    label = \"方向\";"
                  "    fixed_width = true;"
                  "    width = 55;"
                  "    alignment = centered;"
                  "    : row {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      : spacer { width = 1; }  //两按钮间距"
                  "      : radio_button {"
                  "        key = \"ht-repoff-xw\";"
                  "        label = \"向外\";"
                  "        width = 9.75;"
                  "        height = 1.875;"
                  "      }"
                  "      : spacer { width = 5; }  //两按钮间距"
                  "      : radio_button {"
                  "        key = \"ht-repoff-xl\";"
                  "        label = \"向内\";"
                  "        width = 9.75;"
                  "        height = 1.875;"
                  "      }"
                  "      : spacer { width = 5; }  //两按钮间距"
                  "      : radio_button {"
                  "        key = \"ht-repoff-sx\";"
                  "        label = \"双向\";"
                  "        width = 9.75;"
                  "        height = 1.875;"
                  "      }"
                  "    }  "
                  "  }  "
                  "  : boxed_column {"
                  "    label = \"模式\";  "
                  "    fixed_width = true;"
                  "    width = 55;"
                  "    alignment = centered;"
                  "    : row {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      : spacer { width = 1; }  //两按钮间距"
                  "      : radio_button {"
                  "        key = \"ht-repoff-xd\";"
                  "        label = \"相对\";"
                  "        width = 6;"
                  "        height = 1.875;"
                  "      }"
                  "      : spacer { width = 4; }  //两按钮间距"
                  "      : radio_button {"
                  "        key = \"ht-repoff-jd\";"
                  "        label = \"绝对\";"
                  "        width = 6;"
                  "        height = 1.875;"
                  "      }"
                  "      : spacer { width = 6; }  //两按钮间距"
                  "      : toggle {"
                  "                    key = \"ht-repoff-del\";"
                  "                      label = \"删除原始图形\";"
                  "                      width = 6;"
                  "                      height = 1.875;"
                  "                }"
                  "    }  "
                  "  }  "
                  "  spacer_1; //空行"
                  "  : row {"
                  "    fixed_width = true;"
                  "    alignment = centered;"
                  "    : ok_button { label = \"确定\"; }"
                  "    : spacer { width = 6; }  //两按钮间距    "
                  "    : cancel_button { label = \"取消\"; }"
                  "  }    "
                  "  spacer_1; //空行"
                  "  : text {"
                  "    label = \"HiveTools_Lisp--*蜂巢百工通用CAD画图插件*--咨询QQ:44502559\";"
                  "    alignment = centered; //向中对齐"
                  "  }   "
                  "} //end dialog"

                )
    (write-line str file)
  )
  (close file)
  dcl_file
);DCl临时文件

;;多重偏移主程序
(defun HT-CJ-RepeatOffsetMaster (/ a cs del dir dis en ename_lst flag i last_ename len lst2 lw ms num nx obj pysz ss)
  (setq last_ename (entlast)
    lst2 '()) ;备用
  (if
    (and (= (length htg_repoff_pyjl) (length htg_repoff_pycs)) (> (length htg_repoff_pyjl) 0) (> (length htg_repoff_pycs) 0))
    (progn
      (setq nx 0)
      (repeat (length htg_repoff_pyjl)
        (setq cs (list (nth nx htg_repoff_pyjl) (nth nx htg_repoff_pycs)))
        (setq lst2 (append lst2 (list cs)))
        (setq nx (1+ nx))
      )
      (setq dir htg_repoff_dir)
      (setq ms  htg_repoff_pyms)
      (setq del htg_repoff_del)
    )
    (progn
      (alert "输入的距离与次数不匹配，请重新输入！")
      (HT-Form3-Load)
    )
  )
  (setq nx 0)
  (repeat (length htg_repoff_pyjl)
    (if (= (nth nx htg_repoff_pyjl) 0)
      (progn
        (alert "距离不能为0，请重新输入！")
        (HT-Form3-Load)
      )
    )
    (setq nx (1+ nx))
  )
  ;;--------------------------------------
  (while (setq ss (ssget '((0 . "LINE,*POLYLINE,ARC,CIRCLE,SPLINE"))))
    (repeat (setq len (sslength ss))
      (setq en (ssname ss (setq len (1- len))));原始对象ename
      (setq obj (vlax-ename->vla-object en)) ;原始对象vla
      (setq lw (car (HT-Pline-ClockWise en)))
      (setq i 0
        num (length lst2)
      )
      ;;分类判断后执行偏移
      (if (or (= ms "X") (= ms "x"))
        ;;--------------------------------------
        ;;相对模式
        (cond
          ;圆及圆弧下3种模式
          ((or (= "ARC" (cdr (assoc 0 (entget en))))
             (= "CIRCLE" (cdr (assoc 0 (entget en))))
           )
            (cond
              ((= dir "W")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (car pysz))
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
              )
              ((= dir "N")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (- (car pysz)))
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
              )
              ((= dir "S")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (car pysz))
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
                (setq obj (vlax-ename->vla-object en))
                (setq i 0)
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (- (car pysz)))
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
              )
            )
          ) ;cond1
          ;;--------------------------------------
          ;多段线下3种模式
          (t
            (cond
              ((= dir "W")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if (null lw)
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
              )
              ((= dir "N")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if lw
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
              )
              ((= dir "S")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if (null lw)
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
                (setq obj (vlax-ename->vla-object en))
                (setq i 0)
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if lw
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                    (setq obj (vlax-ename->vla-object (entlast)))
                  )
                );repeat
              )
            )
          );cond2
        )
        ;;相对模式
        ;;--------------------------------------
        ;;绝对模式
        (cond
          ;圆及圆弧下3种模式
          ((or (= "ARC" (cdr (assoc 0 (entget en))))
             (= "CIRCLE" (cdr (assoc 0 (entget en))))
           )
            (cond
              ((= dir "W")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (car pysz))
                  )
                );repeat
              )
              ((= dir "N")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (- (car pysz)))
                  )
                );repeat
              )
              ((= dir "S")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (car pysz))
                  )
                ) ;repeat
                (setq i 0)
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (vla-Offset obj (- (car pysz)))
                  )
                );repeat
              )
            )
          ) ;cond1
          ;;--------------------------------------
          ;多段线下3种模式
          (t
            (cond
              ((= dir "W")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if (null lw)
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                  )
                );repeat
              )
              ((= dir "N")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if lw
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                  )
                );repeat
              )
              ((= dir "S")
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if (null lw)
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                  )
                );repeat
                (setq obj (vlax-ename->vla-object en))
                (setq i 0)
                (repeat num
                  (setq pysz (nth i lst2)
                    i (1+ i)
                  );setq
                  (repeat (cadr pysz)
                    (if lw
                      (setq dis (- (car pysz)))
                      (setq dis (car pysz))
                    )
                    (vla-Offset obj dis)
                  )
                );repeat
              )
            )
          );cond2
        )
        ;;绝对模式
        ;;--------------------------------------
      );if
    ) ;repeat
    (if (= del "Y")
      (mapcar 'entdel (HT-SS->List ss))
    )
  );while
  (setq ename_lst (HT-Get-EntAfterObjects last_ename))
  (HT-Highlight-EnameList ename_lst htg_doc)
)

