(defun HT-QT-PgpModify (/ first)
  (vl-load-com)
  (setq htg-*error*-bak *error*);backup
  (defun *error* (msg)
    (setq *error* htg-*error*-bak) ;restor
    (setvar "osmode" htg_os)
    (setvar "nomutt" 0)
    (setvar "cmdecho" 1)
    (print msg)
  )
  ;;system variable setting
  ;;--------------------------------------
  (setvar "cmdecho" 0)
  (if (< (setq htg_os (getvar "osmode")) 16384)
    (setvar "osmode" (+ htg_os 16384))
  );if
  ;;--------------------------------------
  (setq first T)
  (HT-Form4-Load first)
  ;;--------------------------------------
  ;;(command)
  (setq *error* htg-*error*-bak) ;restore
  (setvar "osmode" htg_os)
  (setvar "cmdecho" 1)
  (princ)
)

(defun HT-Form4-Load (first / dcl_file dcl_id dialog_return highlight keys list_txt old_key point_lst up_input up_mod_input)
  (setq dcl_id (load_dialog (setq dcl_file (HT-Write-Dcl-Form4))))
  (vl-file-delete dcl_file)
  (setq dialog_return 2)
  (while (= dialog_return 2)
    (new_dialog "ht_pgp_modify" dcl_id)
    ;-->-->-对话框初始化->-->--
    (setq keys '( "ht-pgp-source-search"  "ht-pgp-source-list"
                  "ht-pgp-add-source"     "ht-pgp-add-new"
                  "ht-pgp-modify-source"  "ht-pgp-modify-current"  "ht-pgp-modify-new"
                  "ht-pgp-modfiy-open"    "ht-pgp-delete-action"   "ht-pgp-delete-active"   "ht-pgp-add-active"    "ht-pgp-modify-active"
                  "accept" "cancel"
                )
    )
    (progn ;;启动默认赋值
      (setq list_txt (HT-Modify-ReadAcadPgp))
      (start_list "ht-pgp-source-list")
      (mapcar 'add_list list_txt)
      (end_list)
      (set_tile "ht-pgp-modify-active" "1")
    ) ;progn

    (setq
      point_lst nil           ;;int类型
      old_key nil             ;下级动作比较变量，在此定为局部变量
      highlight ""
      up_input nil
      up_mod_input nil
    )
    ;;检测备份并赋值
    (foreach key keys
      (action_tile key "(HT-Action-Form4-Keys $key $value)")
    ) ;foreach
    ;--<--<-对话框初始化完成-<--<--

    (setq dialog_return (start_dialog)) ;显示对话框且交付控制权
    (setq first nil)
  );while
  (unload_dialog dcl_id) ;卸载对话框
  (if (= dialog_return 1)
    (print (if (HT-Modify-WirteAcadPgp list_txt) "快捷键已修改成功！" "未修改成功！"))
  )
);;对话框主程序


;控件的动作触发
(defun HT-Action-Form4-Keys (key value / current_key)
  (setq current_key (list key value))
  (cond
    ;刚进入搜索框内，不激活动作
    ((and (= (car old_key) nil) (= key "ht-pgp-source-search") (= value "")) nil)
    ((and (= (car old_key) nil) (= key "ht-pgp-source-search")(/= value "")) (HT-Get-Form4-Data key value))
    ;;两次action完全相同时，只有搜索放行
    ((equal current_key old_key)
      (cond
        ((equal key "ht-pgp-source-search") (HT-Get-Form4-Data key value))
        ((equal key "ht-pgp-source-list") (HT-Get-Form4-Data key value))
        (T nil)
      )
    )
    ;;两次action不同时
    (T
      (progn
        (if (equal (car old_key) "ht-pgp-source-search")
          (setq highlight (if (null point_lst)
                            ""
                            (itoa (last point_lst))
                          )
          )
        )
        (cond
          ((= key "accept") (done_dialog 1))
          ((= key "cancel") (done_dialog 0))
          ((and (= (car old_key) "ht-pgp-source-search") (/= key "ht-pgp-source-search")) (set_tile "ht-pgp-source-list" highlight))
          ((and (= (car old_key) "ht-pgp-add-new")(/= key "ht-pgp-add-new")) nil)
          ((and (= (car old_key) "ht-pgp-add-new") (= key "ht-pgp-add-source")) nil)
          ((or
             (= key "ht-pgp-modfiy-open")
             (= key "ht-pgp-delete-active")
             (= key "ht-pgp-add-active")
             (= key "ht-pgp-modify-active")

             (= key "ht-pgp-source-search")
             (= key "ht-pgp-source-list")

             (= key "ht-pgp-delete-action")

             (= key "ht-pgp-add-source")
             (= key "ht-pgp-add-new")

             (= key "ht-pgp-modify-new")
           ) (HT-Get-Form4-Data key value))
          (T nil)
        )
      )
    );;cond_2级
  )  ;cond_1级
  (setq old_key (list key value))
)


;;动作触发、界面值刷新及备份(放在HT-Action-Form4-Keys修改不了)
(defun HT-Get-Form4-Data (current_action value / insert key next point return row_txt txt_str user_source_pgp userpgp value_1 value_2)

  ;;根据current_action后的关联动作修改各key的_bak值
  (cond
    ;;直接修改PGP文件
    ((= current_action "ht-pgp-modfiy-open")
      (HT-Modify-PgpSourceFile)
    )

    ;;删除激活
    ((= current_action "ht-pgp-delete-active")
      ;更新
      (mode_tile "ht-pgp-delete-action"  0)
      (mode_tile "ht-pgp-add-source"  1)
      (mode_tile "ht-pgp-add-new"  1)
      (mode_tile "ht-pgp-modify-new" 1)
      (set_tile "ht-pgp-source-list" highlight)
    )

    ;;添加激活
    ((= current_action "ht-pgp-add-active")
      ;更新
      (mode_tile "ht-pgp-delete-action"  1)
      (mode_tile "ht-pgp-add-source"  0)
      (mode_tile "ht-pgp-add-new"  0)
      (mode_tile "ht-pgp-modify-new" 1)
      (set_tile "ht-pgp-source-list" highlight)
    )

    ;;修改激活
    ((= current_action "ht-pgp-modify-active")
      ;更新
      (mode_tile "ht-pgp-delete-action"  1)
      (mode_tile "ht-pgp-add-source"  1)
      (mode_tile "ht-pgp-add-new"  1)
      (mode_tile "ht-pgp-modify-new" 0)
      (set_tile "ht-pgp-source-list" highlight)
    )

    ;;搜索
    ((= current_action "ht-pgp-source-search")
      ;;取得当前value的值进行搜索
      (if (<= (atoi highlight) 0)
        (setq point -1)
        (setq point (atoi highlight))
      )
      (setq point (HT-modify-SearchVauleInPgp (1+ point) value list_txt))
      (setq highlight (itoa point))
      ;;两次搜索的指针组表,car为最新
      (if point_lst
        (cond
          ((= (length point_lst) 1)  (setq point_lst (cons point point_lst)))
          (T (setq point_lst (list point (car point_lst))))
        )
        (setq point_lst (cons point point_lst))
      )
      ;亮显搜到的条目
      (set_tile "ht-pgp-source-list" (itoa point))
      ;;清空添加和修改显示区
      (progn
        (set_tile "ht-pgp-modify-source" "")
        (set_tile "ht-pgp-modify-current" "")
        (set_tile "ht-pgp-modify-source" "")
        (set_tile "ht-pgp-modify-current" "")
      )
    ) ;;cond_搜索框


    ;;列表框
    ((= current_action "ht-pgp-source-list")
      ;更新
      (if (= value "")
        (set_tile "ht-pgp-source-list" highlight)
        (progn
          (set_tile "ht-pgp-source-list" value)
          (setq highlight value)
        )
      )
      (if point_lst
        (setq point_lst (list (car point_lst) (atoi highlight)))
        (setq point_lst (cons (atoi highlight) point_lst))
      )
      ;;取list_box的当前行解析后显示到修改区
      (progn
        (setq txt_str (nth (atoi highlight) list_txt))
        (setq userpgp (HT-Modify-StrParse txt_str))
        (if (or
              (null userpgp)
              (> (length userpgp) 3)
            )
          (progn
            (set_tile "ht-pgp-modify-source" "")
            (set_tile "ht-pgp-modify-current" "")
            (set_tile "ht-pgp-modify-new" "")
          )
          (progn
            (set_tile "ht-pgp-modify-source" (last userpgp))
            (set_tile "ht-pgp-modify-current" (car userpgp))
            (set_tile "ht-pgp-modify-new" "")
          )
        )
      )
    ) ;;cond_列表框

    ;;添加原始命令
    ((= current_action "ht-pgp-add-source")
      ;更新
      (mode_tile "ht-pgp-delete-action"  1)
      (mode_tile "ht-pgp-add-new" 0)
      (mode_tile "ht-pgp-modify-new" 1)
      (set_tile "ht-pgp-source-list" highlight)
    )
    ((= current_action "ht-pgp-add-new")
      ;更新
      (mode_tile "ht-pgp-delete-action"  1)
      (mode_tile "ht-pgp-add-source" 0)
      (mode_tile "ht-pgp-modify-new" 1)
      (set_tile "ht-pgp-source-list" highlight)
      (setq return (HT-Add-ListTxt list_txt highlight))
      (setq
        list_txt (car return)
        highlight (cadr return)
      )
    )

    ;;修改
    ((= current_action "ht-pgp-modify-new")
      ;更新
      (mode_tile "ht-pgp-delete-action"  1)
      (mode_tile "ht-pgp-add-source"  1)
      (mode_tile "ht-pgp-add-new"  1)
      ;(set_tile "ht-pgp-source-list" highlight)
      (setq return (HT-Modify-ListTxt list_txt highlight))
      (setq
        list_txt (car return)
        highlight (cadr return)
      )
    )

    ;;删除选中项
    ((= current_action "ht-pgp-delete-action")
      ;更新
      (mode_tile "ht-pgp-add-source"  1)
      (mode_tile "ht-pgp-add-new"  1)
      (mode_tile "ht-pgp-modify-new" 1)
      (set_tile "ht-pgp-source-list" highlight)
      (setq return (HT-Delete-ListTxt list_txt highlight))
      (setq
        list_txt (car return)
        highlight (cadr return)
      )
    )
    (T nil)
  );cond
)




;生成临时Dcl文件 返回文件名
(defun HT-Write-Dcl-Form4 (/ dcl_file file)
  (setq dcl_file (vl-filename-mktemp nil nil ".Dcl"))
  (setq file (open dcl_file "w"))
  (foreach str '(
                  "ht_pgp_modify : dialog {"
                  "  label = \"PGP快捷键修改 <菜鸟版>\";"
                  "  initial_focus= \"ok\";"

                  "  : row {"

                  "   : boxed_column {"
                  "      label = \"ACAD.PGP文件内容：\";"
                  "      fixed_width = true;"
                  "      fixed_height = true;"
                  "      width = 50;"
                  "      height = 19;"
                  "      alignment = centered;"

                  "    : column {"
                  "      fixed_width = true;"
                  "      fixed_height = true;"
                  "      alignment = centered;"

                  "        : edit_box {"
                  "          fixed_width = true;"
                  "          alignment = centered;"
                  "          key = \"ht-pgp-source-search\";"
                  "          label = \"搜索：\";"
                  "          edit_width = 37;"
                  "        }"

                  "      : spacer { height = 0.5; }  //两按钮间距"

                  "       : list_box{"
                  "         label= \"\";"
                  "         key= \"ht-pgp-source-list\";"
                  "         height=15;"
                  "         fixed_width_font = true;"
                  "         edit_width = 40;"
                  "        }"
                  "  }  //column"
                  "}  //boxed_column  pgp内容"

                  "  : column {  //修改与添加组列"
                  ;;添加组
                  "  : boxed_column {"
                  "    label = \"添加:\";  "
                  "    fixed_width = true;"
                  "    width = 50;"
                  "    height = 6;"
                  "    alignment = centered;"

                  "    : column {"
                  "      fixed_width = true;"
                  "      fixed_height = true;"
                  "      alignment = centered;"

                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-pgp-add-source\";"
                  "      label = \"原始命令:\";"
                  "      is_enabled = false;"
                  "      edit_width = 30;"
                  "    }"

                  "      : spacer { height = 0.5; }  //两按钮间距"

                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-pgp-add-new\";"
                  "      label = \"用户设置:\";"
                  "      is_enabled = false;"
                  "      edit_width = 30;"
                  "    }"

                  "      : spacer { height = 0.5; }  //两按钮间距"

                  "  : text {"
                  "    label = \"     ->>    原始命令 -> 用户设置 -> 回车 ->>\";"
                  "    alignment = centered; //向中对齐"
                  "  }   "



                  "    }  //column"
                  "  }  //boxed_column  添加"

                  ;;修改组
                  "  : boxed_column {"
                  "    label = \"修改:\";  "
                  "    fixed_width = true;"
                  "    width = 50;"
                  "    height = 9;"
                  "    alignment = centered;"

                  "    : column {"
                  "      fixed_width = true;"
                  "      fixed_height = true;"
                  "      alignment = centered;"

                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-pgp-modify-source\";"
                  "      label = \"原始命令:\";"
                  "      is_enabled = false;"
                  "      edit_width = 30;"
                  "    }"

                  "      : spacer { height = 0.5; }  //两按钮间距"

                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-pgp-modify-current\";"
                  "      label = \"当前设置:\";"
                  "      is_enabled = false;"
                  "      edit_width = 30;"
                  "    }"

                  "      : spacer { height = 0.5; }  //两按钮间距"

                  "    : edit_box {"
                  "      fixed_width = true;"
                  "      alignment = centered;"
                  "      key = \"ht-pgp-modify-new\";"
                  "      label = \"用户设置:\";"
                  "      is_enabled = true;"
                  "      edit_width = 30;"
                  "    }"

                  "    }  //column"
                  "  }  //boxed_column 修改"

                  "}  //column //添加与修改组列"

                  "}  //row  pgp与添加组行"


                  ;;操作选项
                  "  : boxed_column {"
                  "    label = \"操作选项:\";  "
                  "    alignment = centered;"

                  "       : row {"
                  "          fixed_width = true;"
                  "          fixed_height = true;"
                  "          alignment = centered;"

                  "          : spacer { width = 0.5; }  //两按钮间距"

                  "          : button {"
                  "            label = \"直接修改PGP\";"
                  "            width = 20;"
                  "            key = \"ht-pgp-modfiy-open\";"
                  "            is_enabled = true;"
                  "          }"

                  "          : spacer { width = 5; }  //两按钮间距"

                  "          : button {"
                  "            label = \"删除选中项\";"
                  "            width = 20;"
                  "            key = \"ht-pgp-delete-action\";"
                  "            is_enabled = false;"
                  "          }"

                  "          : spacer { width = 5; }  //两按钮间距"

                  "          : radio_button {"
                  "            key = \"ht-pgp-delete-active\";"
                  "            label = \"删除\";"
                  "            width = 9.75;"
                  "            height = 1.875;"
                  "         }"

                  "          : spacer { width = 5; }  //两按钮间距"

                  "          : radio_button {"
                  "            key = \"ht-pgp-add-active\";"
                  "            label = \"添加\";"
                  "            width = 9.75;"
                  "            height = 1.875;"
                  "         }"

                  "          : spacer { width = 5; }  //两按钮间距"

                  "          : radio_button {"
                  "            key = \"ht-pgp-modify-active\";"
                  "            label = \"修改\";"
                  "            width = 9.75;"
                  "            height = 1.875;"
                  "         }"

                  "    }  //row"
                  "  }  //boxed_column"

                  "  spacer_1; //空行"
                  "  : row {"
                  "    fixed_width = true;"
                  "    alignment = centered;"
                  "    : ok_button { label = \"确定\"; }"
                  "    : spacer { width = 6; }  //两按钮间距  "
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


;;返回ACAD.pgp全文内容
(defun HT-Modify-ReadAcadPgp (/ file path txt txt_str)
  (setq path (findfile "ACAD.pgp"))
  (setq file (open path "r"))
  (setq txt nil)
  (while (setq txt_str (read-line file))
    (setq txt (append txt (list txt_str)))
  )
  (close file)
  txt
)


;;全文覆盖ACAD.pgp,成功返回T
(defun HT-Modify-WirteAcadPgp (txt_lst / file path)
  (setq path (findfile "ACAD.pgp"))
  (setq file (open path "w"))
  (foreach str txt_lst
    (write-line str file)
  )
  (close file)
  (setvar "re-init" 16)
  T
)


;;直接修改pgp源文件
(defun HT-Modify-PgpSourceFile (/ path shell)
  (setq path (findfile "ACAD.pgp"))
  (setq shell (vlax-get-or-create-object "WScript.Shell"))
  (vlax-invoke-method shell 'Sendkeys "{Esc 2}")
  (vlax-invoke-method shell 'Sendkeys (strcat "{(}startapp \"notepad\" " (vl-prin1-to-string path) "{)}{Enter}"))
  (vlax-invoke-method shell 'Sendkeys "{Esc}{Esc}{Esc}")
  (vlax-release-object shell)
  (princ)
)

;;返回int类型的point，不分大小写搜索
(defun HT-Modify-SearchVauleInPgp (start variable pgp_lst / end len next)
  (setq variable (strcase variable))
  (setq
    len (length pgp_lst)
    next T
    len (1- len)
  )
  (while next
    (if (setq end (= start len))
      (setq start 0)
      (if  (wcmatch (strcase (nth start pgp_lst)) (strcat "*" variable "*"))
        (setq next nil)
      )
    )
    (setq start (1+ start))
  )
  (1- start)
)

;;解析3AL,*3DALIGN为字符串表
(defun HT-Modify-StrParse (txt)
  (if txt
    (if (or
          (= (substr txt 1 1) ";")
          (= (substr txt 1 1) " ")
          (= (substr txt 1 1) "")
        )
      nil
      (read (strcat "(\"" (vl-string-subst "\"\"" "*" (vl-string-subst  "\"\"" "," txt)) "\")"))
    )
    nil
  )
);defun_end


;;向lisp_txt添加文本行,并亮显到list_Box
(defun HT-Add-ListTxt (txt_lst index / current_input insert row_txt value_1 value_2)
  (setq value_1 (get_tile "ht-pgp-add-source"))
  (setq value_2 (get_tile "ht-pgp-add-new"))
  (setq current_input (list value_1 value_2))
  (setq insert (length txt_lst))
  (cond
    ;;某一项为空时
    ((and (= value_1 "") (/= value_2 "")) nil)
    ((and (/= value_1 "") (= value_2 "")) nil)
    ;;两次输入相同时
    ((equal up_input current_input) nil)
    ;;空行和其它输入
    (T
      (if (and (= value_1 "") (= value_2 ""))
        (setq row_txt "")
        (setq row_txt (strcat value_2 "," "\t" "*" value_1))
      )
      (setq txt_lst (append txt_lst (list row_txt)))
      ;刷新
      (start_list "ht-pgp-source-list" 2)
      (add_list row_txt)
      (end_list)
      (set_tile "ht-pgp-source-list" (itoa insert))
      (setq index (itoa insert))
      (setq up_input (list value_1 value_2))
    )
  )
  (list txt_lst index)
)

;;修改lisp_txt文本行,并亮显到list_Box
(defun HT-Modify-ListTxt (txt_lst index / new_txt old_txt value_1 value_2 value_3)
  (setq value_1 (get_tile "ht-pgp-modify-source"))
  (setq value_2 (get_tile "ht-pgp-modify-current"))
  (setq value_3 (get_tile "ht-pgp-modify-new"))
  (if (or
        (= value_3 up_mod_input)
        (= value_3 "")
        (= value_3 " ")
      )
    nil
    (if (or
          (= (substr value_1 1 1) " ")
          (= (substr value_1 1 1) "")
          (= (substr value_2 1 1) " ")
          (= (substr value_2 1 1) "")
          (= (substr value_3 1 1) " ")
          (= (substr value_3 1 1) "")
        )
      nil
      (progn
        (setq old_txt (nth (atoi index) txt_lst))
        (setq new_txt (strcat value_3 "," "\t" "*" value_1))
        (setq txt_lst (subst new_txt old_txt txt_lst))
        (setq up_mod_input value_3)
        ;刷新
        (start_list "ht-pgp-source-list" 1 (atoi index))
        (add_list new_txt)
        (end_list)
        (set_tile "ht-pgp-source-list" index)
      )
    )
  )
  (list txt_lst index)
)


;;删除lisp_txt文本行,并亮显到list_Box
(defun HT-Delete-ListTxt (txt_lst index / del_indext i lst)
  (setq del_indext (atoi index))
  (setq lst nil)
  (setq i (setq len (1- (length txt_lst))))
  ;;不能用vl-remove,它会删除所有重复元素,比如空行
  (while (>= i 0)
    (if (= i del_indext)
      nil
      (setq lst (cons (nth i txt_lst) lst))
    )
    (setq i (1- i))
  )
  (setq txt_lst lst)
  ;刷新
  (start_list "ht-pgp-source-list")
  (mapcar 'add_list txt_lst)
  (end_list)
  (if (= del_indext len)
    (progn
      (set_tile "ht-pgp-source-list" (itoa (1- del_indext)))
      (setq index (itoa (1- del_indext)))
      (list txt_lst index)
    )
    (progn
      (set_tile "ht-pgp-source-list" (itoa del_indext))
      (setq index (itoa del_indext))
      (list txt_lst index)
    )
  )
)


