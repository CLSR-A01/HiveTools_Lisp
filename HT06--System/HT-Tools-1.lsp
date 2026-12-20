;; ==========================================
;; HiveTools_Lisp V1.0 第1页
;; 分组1：显示控制
;; 分组2：选择对象
;; 分组3：其它
;; ==========================================
(defun HT-Tools-1 ()
  (setvar "cmdecho" 0)
  (HT-Form1-Load)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

(defun HT-Form1-Load (/ dcl_file dcl_id dialog_return key keys)
  (vl-load-com)
  (setq dcl_id (load_dialog (setq dcl_file (HT-Write-Dcl-Form1))))  ;;对话框加载
  (vl-file-delete dcl_file)  ;;加载后删除DCL文件
  (setq dialog_return 2)
  (while (= dialog_return 2)  ;;循环控制对话框是否结束
    (new_dialog "ht_tools_1" dcl_id)  ;;创建对话框
    ;;  -->-->-对话框初始化->-->--
    (setq keys '(
      ;; 显示控制
      "ht-xs101" "ht-xs102" "ht-xs103" "ht-xs104" "ht-xs105" "ht-xs106" "ht-xs107" "ht-xs108" "ht-xs109" "ht-xs110"
      "ht-xs201" "ht-xs202" "ht-xs203" "ht-xs204" "ht-xs205" "ht-xs206" "ht-xs207" "ht-xs208" "ht-xs209" "ht-xs210"

      ;; 选择对象
      "ht-xz101" "ht-xz102" "ht-xz103" "ht-xz104" "ht-xz105" "ht-xz106" "ht-xz107" "ht-xz108" "ht-xz109" "ht-xz110"

      ;; 其它
      "ht-qt101" "ht-qt102" "ht-qt103" "ht-qt104" "ht-qt105" "ht-qt106" "ht-qt107" "ht-qt108" "ht-qt109" "ht-qt110"
      "ht-qt201" "ht-qt202" "ht-qt203" "ht-qt204" "ht-qt205" "ht-qt206" "ht-qt207" "ht-qt208" "ht-qt209" "ht-qt210"
      "ht-qt301" "ht-qt302" "ht-qt303" "ht-qt304" "ht-qt305" "ht-qt306" "ht-qt307" "ht-qt308" "ht-qt309" "ht-qt310"

      ;; 系统
      ;; 下一页   系统设置   用户设置     注册     帮助    退出
      "ht-xt103" "ht-xt101" "ht-xt102" "ht-xt105" "help" "cancel"
    ))

    ;; 控件初始化
    (foreach key keys
      (action_tile key "(HT-Action-Form1-Keys $key $value)") ;;点击动作
    ) ;;foreach

    ;; -<--<-对话框初始化完成-<--<--
    (setq dialog_return (start_dialog))  ;;显示对话框并将控制权交给对话框
    (cond
      ((= dialog_return 32105) (alert "联系 QQ：44502559 获取 HiveTools_Lisp 最新版本") (setq dialog_return 2))
      ((= dialog_return 32106) (alert "暂不提供分类使用说明。可用以下方式获得帮助：\n1、登录 QQ 群 533255921 查看相关 gif 演示。\n2、联系 QQ:44502559 咨询！")(setq dialog_return 2))
    )
  ) ;;while
  (unload_dialog dcl_id) ;退出时卸载对话框
  ;; 注意：状态值是16位正整数，即+1~32767之间
  (cond
    ;; 显示控制
    ((= dialog_return 1101) (HT-LayOff))
    ((= dialog_return 1102) (HT-LayNotOff))
    ((= dialog_return 1103) (HT-LayLock))
    ((= dialog_return 1104) (HT-LayNotLock))
    ((= dialog_return 1105) (HT-LayFrz))
    ((= dialog_return 1106) (HT-LayNotFrz))
    ((= dialog_return 1107) (HT-DrawOrderX))
    ((= dialog_return 1108) (HT-DrawOrderY))
    ((= dialog_return 1109) (HT-LayEntHide))
    ((= dialog_return 1110) (HT-LayEntDisplay))

    ((= dialog_return 1201) (HT-LayON))
    ((= dialog_return 1202) (HT-LayUnlockAll))
    ((= dialog_return 1203) (HT-LayThw))
    ((= dialog_return 1204) (HT-LayAllon))
    ((= dialog_return 1205) (HT-LayUnlockSelect))
    ((= dialog_return 1206) (HT-Laymcur))
    ((= dialog_return 1207) (HT-LayP))
    ((= dialog_return 1208) (HT-LayOnlyShowHT))
    ((= dialog_return 1209) (HT-LayOnlyShowUser))
    ((= dialog_return 1210) (HT-LayEntIsoDisplay))

    ;; 选择对象
    ((= dialog_return 2101) (HT-Sel-Txt))
    ((= dialog_return 2102) (HT-Sel-Circle))
    ((= dialog_return 2103) (HT-Sel-Dim))
    ((= dialog_return 2104) (HT-Sel-Hatch))
    ((= dialog_return 2105) (HT-Sel-Filter-Color))
    ((= dialog_return 2106) (HT-Sel-Filter-LayColor))
    ((= dialog_return 2107) (HT-Sel-WithinPline))
    ((= dialog_return 2108) (HT-Sel-WithinPlines))

    ;; 其它
    ((= dialog_return 5101) (HT-QT-TXT-EXPLODE))
    ((= dialog_return 5102) (HT-QT-TXT-RZ))
    ((= dialog_return 5103) (HT-QT-DIM-BZ))
    ((= dialog_return 5104) (HT-QT-TXT-DZBH))
    ((= dialog_return 5105) (HT-QT-TXT-XHFZ))
    ((= dialog_return 5106) (HT-QT-TXT-XHJ))
    ((= dialog_return 5107) (HT-QT-TXT-XHQHZ))
    ((= dialog_return 5108) (HT-QT-TXT-XHJHZ))

    ((= dialog_return 5201) (HT-QT-ERASE-EWW))
    ((= dialog_return 5202) (HT-QT-ERASE-EW))
    ((= dialog_return 5203) (HT-QT-ERASE-ZERO))
    ((= dialog_return 5204) (HT-QT-VIEW-GV))
    ((= dialog_return 5205) (HT-QT-TIME-IT))
    ((= dialog_return 5206) (HT-QT-TIME-ITT))
    ((= dialog_return 5207) (HT-QT-PL-TJ))
    ((= dialog_return 5208) (HT-QT-LayText))

    ((= dialog_return 5301) (HT-QT-KIVI))
    ((= dialog_return 5302) (HT-QT-LayBackup))
    ((= dialog_return 5303) (HT-QT-LayMake))
    ((= dialog_return 5304) (HT-QT-PgpModify))


    ;; 系统
    ((= dialog_return 32103) (HT-Tools-2))
    ((= dialog_return 32101) (HT-Tools-xtsz))
    ((= dialog_return 32102) (HT-Tools-yhsz))
  )
  (princ) ;;防止函数回显
)

(defun HT-Action-Form1-Keys (key value) ;全部控件的点击动作触发
  (cond
    ;; 显示控制
    ((= key "ht-xs101") (done_dialog 1101))
    ((= key "ht-xs102") (done_dialog 1102))
    ((= key "ht-xs103") (done_dialog 1103))
    ((= key "ht-xs104") (done_dialog 1104))
    ((= key "ht-xs105") (done_dialog 1105))
    ((= key "ht-xs106") (done_dialog 1106))
    ((= key "ht-xs107") (done_dialog 1107))
    ((= key "ht-xs108") (done_dialog 1108))
    ((= key "ht-xs109") (done_dialog 1109))
    ((= key "ht-xs110") (done_dialog 1110))

    ((= key "ht-xs201") (done_dialog 1201))
    ((= key "ht-xs202") (done_dialog 1202))
    ((= key "ht-xs203") (done_dialog 1203))
    ((= key "ht-xs204") (done_dialog 1204))
    ((= key "ht-xs205") (done_dialog 1205))
    ((= key "ht-xs206") (done_dialog 1206))
    ((= key "ht-xs207") (done_dialog 1207))
    ((= key "ht-xs208") (done_dialog 1208))
    ((= key "ht-xs209") (done_dialog 1209))
    ((= key "ht-xs210") (done_dialog 1210))

    ;; 选择对象
    ((= key "ht-xz101") (done_dialog 2101))
    ((= key "ht-xz102") (done_dialog 2102))
    ((= key "ht-xz103") (done_dialog 2103))
    ((= key "ht-xz104") (done_dialog 2104))
    ((= key "ht-xz105") (done_dialog 2105))
    ((= key "ht-xz106") (done_dialog 2106))
    ((= key "ht-xz107") (done_dialog 2107))
    ((= key "ht-xz108") (done_dialog 2108))
    
    ;; 其它
    ((= key "ht-qt101") (done_dialog 5101))
    ((= key "ht-qt102") (done_dialog 5102))
    ((= key "ht-qt103") (done_dialog 5103))
    ((= key "ht-qt104") (done_dialog 5104))
    ((= key "ht-qt105") (done_dialog 5105))
    ((= key "ht-qt106") (done_dialog 5106))
    ((= key "ht-qt107") (done_dialog 5107))
    ((= key "ht-qt108") (done_dialog 5108))

    ((= key "ht-qt201") (done_dialog 5201))
    ((= key "ht-qt202") (done_dialog 5202))
    ((= key "ht-qt203") (done_dialog 5203))
    ((= key "ht-qt204") (done_dialog 5204))
    ((= key "ht-qt205") (done_dialog 5205))
    ((= key "ht-qt206") (done_dialog 5206))
    ((= key "ht-qt207") (done_dialog 5207))
    ((= key "ht-qt208") (done_dialog 5208))

    ((= key "ht-qt301") (done_dialog 5301))
    ((= key "ht-qt302") (done_dialog 5302))
    ((= key "ht-qt303") (done_dialog 5303))
    ((= key "ht-qt304") (done_dialog 5304))    

    ;; 系统
    ((= key "ht-xt103") (done_dialog 32103))
    ((= key "ht-xt101") (done_dialog 32101))
    ((= key "ht-xt102") (done_dialog 32102))
    ((= key "ht-xt105") (done_dialog 32105))
    ((= key "help")     (done_dialog 32106))
    ((= key "cancel")   (done_dialog 0))
  )
)

;; 临时生成Dcl文件 返回文件名
(defun HT-Write-Dcl-Form1 (/ dcl_file file)
  (setq dcl_file (vl-filename-mktemp nil nil ".Dcl"))
  (setq file (open dcl_file "w"))
  (foreach str '(
                  "ht_tools_1 : dialog {"
                  "  label = \"HiveTools_Lisp V1.0\";"
                  "  initial_focus= \"cancel\";"
                  "  : row {"
                  "    : boxed_column {"
                  "      label = \"显示控制\";"
                  "      : row {"
                  "        : column {"
                  "          : button { label = \"关闭多选图层\";          key = \"ht-xs101\"; }"
                  "          : button { label = \"关闭非选图层\";          key = \"ht-xs102\"; }"
                  "          : button { label = \"锁定多选图层\";          key = \"ht-xs103\"; }"
                  "          : button { label = \"锁定非选图层\";          key = \"ht-xs104\"; }"
                  "          : button { label = \"冻结多选图层\";          key = \"ht-xs105\"; }"
                  "          : button { label = \"冻结非选图层\";          key = \"ht-xs106\"; }"
                  "          : button { label = \"绘图次序X\";             key = \"ht-xs107\"; }"
                  "          : button { label = \"绘图次序Y\";             key = \"ht-xs108\"; }"
                  "          : button { label = \"隐藏多选对象\";          key = \"ht-xs109\"; }"
                  "          : button { label = \"恢复隐藏对象\";          key = \"ht-xs110\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"打开全部图层\";          key = \"ht-xs201\"; }"
                  "          : button { label = \"解锁全部图层\";          key = \"ht-xs202\"; }"
                  "          : button { label = \"解冻全部图层\";          key = \"ht-xs203\"; }"
                  "          : button { label = \"图层状态全开\";          key = \"ht-xs204\"; }"
                  "          : button { label = \"解锁多选图层\";          key = \"ht-xs205\"; }"
                  "          : button { label = \"指定当前图层\";          key = \"ht-xs206\"; }"
                  "          : button { label = \"恢复图层状态\";          key = \"ht-xs207\"; }"
                  "          : button { label = \"只显专用图层\";          key = \"ht-xs208\"; }"
                  "          : button { label = \"只显用户图层\";          key = \"ht-xs209\"; }"
                  "          : button { label = \"隔离选定对象\";          key = \"ht-xs210\"; }"
                  "        }"
                  "      }"
                  "    }"
                  "    : boxed_column {"
                  "      label = \"选择对象\";"
                  "      : row {"
                  "        : column {"
                  "          : button { label = \"只选文本\";                key = \"ht-xz101\"; }"
                  "          : button { label = \"只选圆\";                  key = \"ht-xz102\"; }"
                  "          : button { label = \"只选标注\";                key = \"ht-xz103\"; }"
                  "          : button { label = \"只选图案\";                key = \"ht-xz104\"; }"
                  "          : button { label = \"颜色过滤选\";              key = \"ht-xz105\"; }"
                  "          : button { label = \"图层过滤选\";              key = \"ht-xz106\"; }"
                  "          : button { label = \"线内选\";                  key = \"ht-xz107\"; }"
                  "          : button { label = \"批量线内选\";              key = \"ht-xz108\"; }"
                  "          : button { label = \"\";                        key = \"ht-xz109\"; }"
                  "          : button { label = \"\";                        key = \"ht-xz110\"; }"
                  "        }"
                  "      }"
                  "    }"
                  "    : boxed_column {"
                  "      label = \"其它\";"
                  "      : row {"
                  "        : column {"
                  "          : button { label = \"炸开文字\";                key = \"ht-qt101\"; }"
                  "          : button { label = \"批量文本旋正\";            key = \"ht-qt102\"; }"
                  "          : button { label = \"PL边长标注\";              key = \"ht-qt103\"; }"
                  "          : button { label = \"递增编号\";                key = \"ht-qt104\"; }"
                  "          : button { label = \"序号递增复制\";            key = \"ht-qt105\"; }"
                  "          : button { label = \"序号原地增加\";            key = \"ht-qt106\"; }"
                  "          : button { label = \"序号加前后缀\";            key = \"ht-qt107\"; }"
                  "          : button { label = \"序号减前后缀\";            key = \"ht-qt108\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt109\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt110\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"斜直线删除\";              key = \"ht-qt201\"; }"
                  "          : button { label = \"直线参照删除\";            key = \"ht-qt202\"; }"
                  "          : button { label = \"零长直线删除\";            key = \"ht-qt203\"; }"
                  "          : button { label = \"旋转视图\";                key = \"ht-qt204\"; }"
                  "          : button { label = \"插入当前时间\";            key = \"ht-qt205\"; }"
                  "          : button { label = \"替换当前时间\";            key = \"ht-qt206\"; }"
                  "          : button { label = \"统计线长\";                key = \"ht-qt207\"; }"
                  "          : button { label = \"提取所有图层名\";          key = \"ht-qt208\"; }"
                  "          : button { label =  \"\";                       key = \"ht-qt209\"; }"
                  "          : button { label =  \"\";                       key = \"ht-qt210\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"CAD病毒专杀\";             key = \"ht-qt301\"; }"
                  "          : button { label = \"备份CAD图层\";             key = \"ht-qt302\"; }"
                  "          : button { label = \"创建常用图层\";            key = \"ht-qt303\"; }"
                  "          : button { label = \"修改快捷键\";              key = \"ht-qt304\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt305\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt306\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt307\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt308\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt309\"; }"
                  "          : button { label = \"\";                        key = \"ht-qt310\"; }"
                  "        }"
                  "      }"
                  "    }"
                  "  }"
                  "  spacer_1; //空行"
                  "  : row {"
                  "    fixed_width = true;"
                  "    alignment = centered;"
                  "    : button { label = \"下一页\";   key = \"ht-xt103\"; }"
                  "    : spacer { width = 2; }"
                  "    : button { label = \"系统设置\"; key = \"ht-xt101\"; }"
                  "    : spacer { width = 2; }"
                  "    : button { label = \"用户设置\"; key = \"ht-xt102\"; }"
                  "    : spacer { width = 2; }"
                  "    : button { label = \"注册\";     key = \"ht-xt105\"; }"
                  "    : spacer { width = 2; }"
                  "    : help_button { label = \"帮助\" ; }"
                  "    : spacer { width = 2; }"
                  "    : cancel_button { label = \"退出\" ; }"
                  "  }"
                  "  spacer_1; //空行"
                  "  : text {"
                  "    label = \"HiveTools_Lisp----*蜂巢百工通用CAD画图插件*----咨询QQ:44502559  QQ群:533255921\";"
                  "    alignment = centered; //向中对齐"
                  "  }"
                  "}"
                )
    (write-line str file)
  )
  (close file)
  dcl_file
)
