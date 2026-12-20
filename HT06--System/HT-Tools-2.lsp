;; ==========================================
;; HiveTools_Lisp V1.0 第2页
;; 分组1：创建对象
;; 分组2：修改对象
;; ==========================================
(defun HT-Tools-2 ()
  (setvar "cmdecho" 0)
  (HT-Form2-Load)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

(defun HT-Form2-Load (/ dcl_file dcl_id dialog_return key keys)
  (vl-load-com)
  (setq dcl_id (load_dialog (setq dcl_file (HT-Write-Dcl-Form2)))) ;;对话框加载
  (vl-file-delete dcl_file)  ;;加载后删除DCL文件
  (setq dialog_return 2)
  (while (= dialog_return 2)  ;;循环控制对话框是否结束
    (new_dialog "ht_tools_2" dcl_id)  ;;创建对话框
    ;;  -->-->-对话框初始化->-->--
    (setq keys '(
      ;; 创建对象
      "ht-cj101" "ht-cj102" "ht-cj103" "ht-cj104" "ht-cj105" "ht-cj106" "ht-cj107" "ht-cj108" "ht-cj109" "ht-cj110"
      "ht-cj201" "ht-cj202" "ht-cj203" "ht-cj204" "ht-cj205" "ht-cj206" "ht-cj207" "ht-cj208" "ht-cj209" "ht-cj210"
      "ht-cj301" "ht-cj302" "ht-cj303" "ht-cj304" "ht-cj305" "ht-cj306" "ht-cj307" "ht-cj308" "ht-cj309" "ht-cj310"
      "ht-cj401" "ht-cj402" "ht-cj403" "ht-cj404" "ht-cj405" "ht-cj406" "ht-cj407" "ht-cj408" "ht-cj409" "ht-cj410"

      ;; 修改对象
      "ht-xg101" "ht-xg102" "ht-xg103" "ht-xg104" "ht-xg105" "ht-xg106" "ht-xg107" "ht-xg108" "ht-xg109" "ht-xg110"
      "ht-xg201" "ht-xg202" "ht-xg203" "ht-xg204" "ht-xg205" "ht-xg206" "ht-xg207" "ht-xg208" "ht-xg209" "ht-xg210"
      "ht-xg301" "ht-xg302" "ht-xg303" "ht-xg304" "ht-xg305" "ht-xg306" "ht-xg307" "ht-xg308" "ht-xg309" "ht-xg310"
      "ht-xg401" "ht-xg402" "ht-xg403" "ht-xg404" "ht-xg405" "ht-xg406" "ht-xg407" "ht-xg408" "ht-xg409" "ht-xg410" 

      ;; 系统
      ;; 上一页   系统设置   用户设置     注册     帮助    退出
      "ht-xt104" "ht-xt101" "ht-xt102" "ht-xt105" "help" "cancel"
    ))
    (foreach key keys
      (action_tile key "(HT-Action-Form2-Keys $key $value)")  ;;点击动作
    )  ;;foreach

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
    ;; 创建对象
    ((= dialog_return 3101) (HT-CJ-ARR-AR))
    ((= dialog_return 3102) (HT-CJ-ARR-ARR))
    ((= dialog_return 3103) (HT-CJ-ARR-AE))
    ((= dialog_return 3104) (HT-CJ-ARR-AEE))
    ((= dialog_return 3105) (HT-CJ-ARR-AG))
    ((= dialog_return 3106) (HT-CJ-BatchOffset))
    ((= dialog_return 3107) (HT-CJ-RepeatOffset))
    ((= dialog_return 3108) (HT-CJ-SS-HY))
    ((= dialog_return 3109) (HT-CJ-SS-BG))
    ((= dialog_return 3110) (HT-CJ-SS-BGG))

    ((= dialog_return 3201) (HT-CJ-SS-ZX))
    ((= dialog_return 3202) (HT-CJ-SS-ZXX))
    ((= dialog_return 3203) (HT-CJ-SS-HX))
    ((= dialog_return 3204) (HT-CJ-SS-HXX))
    ((= dialog_return 3205) (HT-CJ-MAK-XCHL))
    ((= dialog_return 3206) (HT-CJ-MAK-HDKL))
    ((= dialog_return 3207) (HT-CJ-MAKW-JXKL))
    ((= dialog_return 3208) (HT-CJ-MAKW-JXKLL))

    ((= dialog_return 3301) (HT-CJ-DFZL))
    ((= dialog_return 3302) (HT-CJ-XXZL))
    ((= dialog_return 3303) (HT-CJ-COPY-DLDK))
    ((= dialog_return 3304) (HT-CJ-MOVE-DLDK))
    ((= dialog_return 3305) (HT-CJ-COPY-SXDG))
    ((= dialog_return 3306) (HT-CJ-MOVE-SXDG))

    ((= dialog_return 3401) (HT-CJ-3DF2PL))
    ((= dialog_return 3402) (HT-CJ-JKX))
    ((= dialog_return 3403) (HT-CJ-Gear))
    ((= dialog_return 3404) (HT-CJ-JX1))
    ((= dialog_return 3405) (HT-CJ-JX2))
    ((= dialog_return 3406) (HT-CJ-JX3))
    ((= dialog_return 3407) (HT-CJ-JX4))
    ((= dialog_return 3408) (HT-CJ-JX5))
    ((= dialog_return 3409) (HT-CJ-MX))

    ;; 修改对象
    ((= dialog_return 4101) (HT-XG-SelectLay-Mov))
    ((= dialog_return 4102) (HT-XG-SelectLay-Copy))
    ((= dialog_return 4103) (HT-XG-SelectLay-Delete))
    ((= dialog_return 4104) (HT-XG-Curve-Union))
    ((= dialog_return 4105) (HT-XG-Curve-Subtract))
    ((= dialog_return 4106) (HT-XG-Curve-Intersect))
    ((= dialog_return 4107) (HT-XG-SS-RG))
    ((= dialog_return 4108) (HT-XG-SS-RGG))
    ((= dialog_return 4109) (HT-XG-SS-RGH))
    ((= dialog_return 4110) (HT-XG-SC-SXSF))

    ((= dialog_return 4201) (HT-XG-EntAlign))
    ((= dialog_return 4202) (HT-XG-EntArrange))
    ((= dialog_return 4203) (HT-XG-SS-DQQ))
    ((= dialog_return 4204) (HT-XG-SS-DQ))
    ((= dialog_return 4205) (HT-XG-SS-MOV))
    ((= dialog_return 4206) (HT-XG-SS-RF))
    ((= dialog_return 4207) (HT-XG-SS-RFF))
    ((= dialog_return 4208) (HT-XG-SS-RRF))

    ((= dialog_return 4301) (HT-XG-PAI))
    ((= dialog_return 4302) (HT-XG-VV))
    ((= dialog_return 4303) (HT-XG-PL-REVERSE))
    ((= dialog_return 4304) (HT-XG-PL-PLYJ))
    ((= dialog_return 4305) (HT-XG-PL-ZZX))
    ((= dialog_return 4306) (HT-XG-PL-ZYH))
    ((= dialog_return 4307) (HT-XG-PL-JOIN))
    ((= dialog_return 4308) (HT-XG-PL-CLEAR))
    ((= dialog_return 4309) (HT-XG-BHJC))
    ((= dialog_return 4310) (HT-XG-BH))

    ((= dialog_return 4401) (HT-XG-GC))
    ((= dialog_return 4402) (HT-XG-XX))
    ((= dialog_return 4403) (HT-XG-Laycur))

    ;; 系统
    ((= dialog_return 32104) (HT-Tools-1))
    ((= dialog_return 32101) (HT-Tools-xtsz))
    ((= dialog_return 32102) (HT-Tools-yhsz))
  )
  (princ) ;;防止函数回显
)

(defun HT-Action-Form2-Keys (key value) ;全部控件的点击动作触发
  (cond
    ;; 创建对象
    ((= key "ht-cj101") (done_dialog 3101))
    ((= key "ht-cj102") (done_dialog 3102))
    ((= key "ht-cj103") (done_dialog 3103))
    ((= key "ht-cj104") (done_dialog 3104))
    ((= key "ht-cj105") (done_dialog 3105))
    ((= key "ht-cj106") (done_dialog 3106))
    ((= key "ht-cj107") (done_dialog 3107))
    ((= key "ht-cj108") (done_dialog 3108))
    ((= key "ht-cj109") (done_dialog 3109))
    ((= key "ht-cj110") (done_dialog 3110))

    ((= key "ht-cj201") (done_dialog 3201))
    ((= key "ht-cj202") (done_dialog 3202))
    ((= key "ht-cj203") (done_dialog 3203))
    ((= key "ht-cj204") (done_dialog 3204))
    ((= key "ht-cj205") (done_dialog 3205))
    ((= key "ht-cj206") (done_dialog 3206))
    ((= key "ht-cj207") (done_dialog 3207))
    ((= key "ht-cj208") (done_dialog 3208))

    ((= key "ht-cj301") (done_dialog 3301))
    ((= key "ht-cj302") (done_dialog 3302))
    ((= key "ht-cj303") (done_dialog 3303))
    ((= key "ht-cj304") (done_dialog 3304))
    ((= key "ht-cj305") (done_dialog 3305))
    ((= key "ht-cj306") (done_dialog 3306))

    ((= key "ht-cj401") (done_dialog 3401))
    ((= key "ht-cj402") (done_dialog 3402))
    ((= key "ht-cj403") (done_dialog 3403))
    ((= key "ht-cj404") (done_dialog 3404))
    ((= key "ht-cj405") (done_dialog 3405))
    ((= key "ht-cj406") (done_dialog 3406))
    ((= key "ht-cj407") (done_dialog 3407))
    ((= key "ht-cj408") (done_dialog 3408))
    ((= key "ht-cj409") (done_dialog 3409))

    ;; 修改对象
    ((= key "ht-xg101") (done_dialog 4101))
    ((= key "ht-xg102") (done_dialog 4102))
    ((= key "ht-xg103") (done_dialog 4103))
    ((= key "ht-xg104") (done_dialog 4104))
    ((= key "ht-xg105") (done_dialog 4105))
    ((= key "ht-xg106") (done_dialog 4106))
    ((= key "ht-xg107") (done_dialog 4107))
    ((= key "ht-xg108") (done_dialog 4108))
    ((= key "ht-xg109") (done_dialog 4109))
    ((= key "ht-xg110") (done_dialog 4110))

    ((= key "ht-xg201") (done_dialog 4201))
    ((= key "ht-xg202") (done_dialog 4202))
    ((= key "ht-xg203") (done_dialog 4203))
    ((= key "ht-xg204") (done_dialog 4204))
    ((= key "ht-xg205") (done_dialog 4205))
    ((= key "ht-xg206") (done_dialog 4206))
    ((= key "ht-xg207") (done_dialog 4207))
    ((= key "ht-xg208") (done_dialog 4208))

    ((= key "ht-xg301") (done_dialog 4301))
    ((= key "ht-xg302") (done_dialog 4302))
    ((= key "ht-xg303") (done_dialog 4303))
    ((= key "ht-xg304") (done_dialog 4304))
    ((= key "ht-xg305") (done_dialog 4305))
    ((= key "ht-xg306") (done_dialog 4306))
    ((= key "ht-xg307") (done_dialog 4307))
    ((= key "ht-xg308") (done_dialog 4308))
    ((= key "ht-xg309") (done_dialog 4309))
    ((= key "ht-xg310") (done_dialog 4310))

    ((= key "ht-xg401") (done_dialog 4401))
    ((= key "ht-xg402") (done_dialog 4402))
    ((= key "ht-xg403") (done_dialog 4403))

    ;; 系统
    ((= key "ht-xt104") (done_dialog 32104))
    ((= key "ht-xt101") (done_dialog 32101))
    ((= key "ht-xt102") (done_dialog 32102))
    ((= key "ht-xt105") (done_dialog 32105))
    ((= key "help")     (done_dialog 32106))
    ((= key "cancel")   (done_dialog 0))
  )
)

(defun HT-Write-Dcl-Form2 (/ dcl_file file)
  (setq dcl_file (vl-filename-mktemp nil nil ".Dcl"))
  (setq file (open dcl_file "w"))
  (foreach str '(
                  "ht_tools_2 : dialog {"
                  "  label = \"HiveTools_Lisp V1.0\";"
                  "  initial_focus= \"cancel\";"
                  "  : row {"
                  "    : boxed_column {"
                  "      label = \"创建对象\";"
                  "      : row {"
                  "        : column {"
                  "          : button { label = \"横向净距阵列\";            key = \"ht-cj101\"; }"
                  "          : button { label = \"横向偏移阵列\";            key = \"ht-cj102\"; }"
                  "          : button { label = \"纵向净距阵列\";            key = \"ht-cj103\"; }"
                  "          : button { label = \"纵向偏移阵列\";            key = \"ht-cj104\"; }"
                  "          : button { label = \"环形阵列\";                key = \"ht-cj105\"; }"
                  "          : button { label = \"批量偏移\";                key = \"ht-cj106\"; }"
                  "          : button { label = \"多重偏移\";                key = \"ht-cj107\"; }"
                  "          : button { label = \"外包圆\";                  key = \"ht-cj108\"; }"
                  "          : button { label = \"外包框\";                  key = \"ht-cj109\"; }"
                  "          : button { label = \"批量外包框\";              key = \"ht-cj110\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"竖向中线XL\";              key = \"ht-cj201\"; }"
                  "          : button { label = \"批量中线XL\";              key = \"ht-cj202\"; }"
                  "          : button { label = \"单个中线L\";               key = \"ht-cj203\"; }"
                  "          : button { label = \"批量中线L\";               key = \"ht-cj204\"; }"
                  "          : button { label = \"根据线长画料\";            key = \"ht-cj205\"; }"
                  "          : button { label = \"画洞口线\";                key = \"ht-cj206\"; }"
                  "          : button { label = \"正交矩形开料1\";           key = \"ht-cj207\"; }"
                  "          : button { label = \"正交矩形开料2\";           key = \"ht-cj208\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj209\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj210\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"等分阵列\";                key = \"ht-cj301\"; }"
                  "          : button { label = \"斜线阵列\";                key = \"ht-cj302\"; }"
                  "          : button { label = \"单列等宽复制\";            key = \"ht-cj303\"; }"
                  "          : button { label = \"单列等宽移动\";            key = \"ht-cj304\"; }"
                  "          : button { label = \"竖向等高复制\";            key = \"ht-cj305\"; }"
                  "          : button { label = \"竖向等高移动\";            key = \"ht-cj306\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj307\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj308\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj309\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj310\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"取面轮廓\";                key = \"ht-cj401\"; }"
                  "          : button { label = \"渐开线\";                  key = \"ht-cj402\"; }"
                  "          : button { label = \"齿轮\";                    key = \"ht-cj403\"; }"
                  "          : button { label = \"长宽矩形\";                key = \"ht-cj404\"; }"
                  "          : button { label = \"两点矩形\";                key = \"ht-cj405\"; }"
                  "          : button { label = \"动态矩形\";                key = \"ht-cj406\"; }"
                  "          : button { label = \"三点矩形\";                key = \"ht-cj407\"; }"
                  "          : button { label = \"旋转矩形\";                key = \"ht-cj408\"; }"
                  "          : button { label = \"自动描线\";                key = \"ht-cj409\"; }"
                  "          : button { label = \"\";                        key = \"ht-cj410\"; }"
                  "        }"
                  "      }"
                  "    }"
                  "    : boxed_column {"
                  "      label = \"修改对象\";"
                  "      : row {"
                  "        : column {"
                  "          : button { label = \"选层移动\";               key = \"ht-xg101\"; }"
                  "          : button { label = \"选层复制\";               key = \"ht-xg102\"; }"
                  "          : button { label = \"选层删除\";               key = \"ht-xg103\"; }"
                  "          : button { label = \"多段线加\";               key = \"ht-xg104\"; }"
                  "          : button { label = \"多段线减\";               key = \"ht-xg105\"; }"
                  "          : button { label = \"多段线交\";               key = \"ht-xg106\"; }"
                  "          : button { label = \"顺转90度\";               key = \"ht-xg107\"; }"
                  "          : button { label = \"逆转90度\";               key = \"ht-xg108\"; }"
                  "          : button { label = \"批量顺转90度\";           key = \"ht-xg109\"; }"
                  "          : button { label = \"双向缩放\";               key = \"ht-xg110\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"实体对齐\";               key = \"ht-xg201\"; }"
                  "          : button { label = \"实体排列\";               key = \"ht-xg202\"; }"
                  "          : button { label = \"双向中心对齐\";           key = \"ht-xg203\"; }"
                  "          : button { label = \"水平中心对齐\";           key = \"ht-xg204\"; }"
                  "          : button { label = \"正交移动\";               key = \"ht-xg205\"; }"
                  "          : button { label = \"两点旋正\";               key = \"ht-xg206\"; }"
                  "          : button { label = \"选择集旋正\";             key = \"ht-xg207\"; }"
                  "          : button { label = \"批量旋正\";               key = \"ht-xg208\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg209\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg210\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"Z轴拍平\";                key = \"ht-xg301\"; }"
                  "          : button { label = \"镜像\";                   key = \"ht-xg302\"; }"
                  "          : button { label = \"多段线反向\";             key = \"ht-xg303\"; }"
                  "          : button { label = \"多边形圆角\";             key = \"ht-xg304\"; }"
                  "          : button { label = \"PL圆弧拉直\";             key = \"ht-xg305\"; }"
                  "          : button { label = \"PL直段转圆弧\";           key = \"ht-xg306\"; }"
                  "          : button { label = \"连接多段线\";             key = \"ht-xg307\"; }"
                  "          : button { label = \"PL节点清理\";             key = \"ht-xg308\"; }"
                  "          : button { label = \"闭合检查\";               key = \"ht-xg309\"; }"
                  "          : button { label = \"闭合多段线\";             key = \"ht-xg310\"; }"
                  "        }"
                  "        : column {"
                  "          : button { label = \"特性重置\";               key = \"ht-xg401\"; }"
                  "          : button { label = \"改为虚线\";               key = \"ht-xg402\"; }"
                  "          : button { label = \"改为当前层\";             key = \"ht-xg403\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg404\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg405\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg406\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg407\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg408\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg409\"; }"
                  "          : button { label = \"\";                       key = \"ht-xg410\"; }"
                  "        }"
                  "      }"
                  "    }"
                  "  }"
                  "  spacer_1; //空行"
                  "  : row {"
                  "    fixed_width = true;"
                  "    alignment = centered;"
                  "    : button { label = \"上一页\"; key = \"ht-xt104\"; }"
                  "    : spacer { width = 2; }"
                  "    : button { label = \"系统设置\"; key = \"ht-xt101\"; }"
                  "    : spacer { width = 2; }"
                  "    : button { label = \"用户设置\"; key = \"ht-xt102\"; }"
                  "    : spacer { width = 2; }"
                  "    : button { label = \"注册\"; key = \"ht-xt105\"; }"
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
