;; 必须同 HT-Install-Excel-Function.lsp HT-Install-Necessary-Function.lsp 这两个文件合并成一个lsp文件后再一起编译
(vl-load-com)

;;**全局变量初始化-->前置赋值**(安装专用)
;;**升级时注意检查图层表 htg_preLayerList htg_layerList 和变量表 htg_varList 的内容是否需要更新
(defun HT-DefaultValue ()
  ;;旧的图层类变量
  (setq htg_preLayerList '(
                            "layer10"
                            "layer9"
                            "layer8"
                            "layer7"
                            "layer6"
                            "layer5"
                            "layer4"
                            "layer3"
                            "layer2"
                            "layer1"
                          )
  )

  ;;图层类变量_2
  (setq htg_layerList '("ZMR_001" "ZMR_002" "ZMR_003" "ZMR_004" "ZMR_005" "ZMR_006" "ZMR_007"
                         "ZMR_008" "ZMR_009" "ZMR_010" "ZMR_011" "ZMR_012" "ZMR_013" "ZMR_014"
                         "ZMR_015" "ZMR_016" "ZMR_017" "ZMR_018" "ZMR_019" "ZMR_051" "ZMR_052"
                         "ZMR_053" "ZMR_054" "ZMR_055" "ZMR_056" "ZMR_057" "ZMR_058" "ZMR_059"
                         "ZMR_060" "ZMR_061" "ZMR_062" "ZMR_063" "ZMR_064" "ZMR_065" "ZMR_081"
                         "ZMR_082" "ZMR_083" "ZMR_084" "ZMR_085" "ZMR_086" "ZMR_087" "ZMR_088"
                         "ZMR_089" "ZMR_090" "ZMR_091" "ZMR_092" "ZMR_093"
                         "ZMR_101辅助线" "ZMR_102分格线" "ZMR_103分缝" "ZMR_104分缝" "ZMR_105分缝"
                         "ZMR_106外贴边界线" "ZMR_107灯孔" "ZMR_108揭纸边界" "ZMR_109遮盖" "ZMR_110编号"
                         "ZMR_111门洞" "ZMR_112窗洞" "ZMR_113镂空洞口" "ZMR_114压条" "ZMR_115飘窗" "ZMR_116栏杆"
                         "ZMR_117柱子" "ZMR_118横梁" "ZMR_119院墙" "ZMR_120连廊" "ZMR_121楼梯或台阶" "ZMR_122瓦面"
                         "ZMR_123核心筒" "ZMR_124辅助看线" "ZMR_125底图" "ZMR_126切开线" "ZMR_127修剪区域"
                         "ZMR_128审核意见" "ZMR_129标注" "ZMR_201造型断面" "ZMR_202精雕范围" "ZMR_203临时料位轮廓线"
                         "ZMR_204曲面雕刻线" "ZMR_205锥刀勾线" "ZMR_206投影勾线"
                         "ZMR_301区域雕刻" "ZMR_302区域雕刻" "ZMR_303区域雕刻" "ZMR_304区域雕刻" "ZMR_305区域雕刻"
                         "ZMR_306区域雕刻" "ZMR_307区域雕刻" "ZMR_308区域雕刻" "ZMR_309区域雕刻"
                         "ZMR_401勾线" "ZMR_402勾线" "ZMR_403勾线" "ZMR_404勾线" "ZMR_405勾线"
                         "ZMR_406勾线" "ZMR_407勾线" "ZMR_408勾线" "ZMR_409勾线"
                       )
  ) ;htg_layerList 全局变量初始值，存入注册表的“laylst_ht”项


  ;;命令调用参数类变量
  (setq htg_varList '(
                       ("off_dir" "W")
                       ("off_dis" "1")
                       ("off_del" "N")
                       ("bg_off_dis" "0")
                       ("arr_num" "2")
                       ("arr_ang" "360")
                       ("arr_dis1" "4")
                       ("arr_dis2" "10")
                       ("repoff_pyjl" "-10,5,20,30")
                       ("repoff_pycs" "1,2,3,1")
                       ("repoff_dir" "W")
                       ("repoff_pyms" "X")
                       ("repoff_del" "N")
                       ("ar_ms" "J")
                       ("ar_num" "2")
                       ("mi_hva" "1")
                       ("mi_hv" "5")
                       ("mi_del" "N")
                       ("pl_jd" "0")
                       ("ss_movdis" "10")
                       ("txt_lay" "ZMR_008")
                       ("txt_bh1" "1")
                       ("txt_h1" "600")
                       ("tj_sc" "1")
                       ("wall_gd" "2900")
                       ("wall_hd" "100")
                       ("wall_dis" "400")
                       ("roof_gd" "1000")
                       ("roof_wh" "150")
                       ("roof_eave" "400")
                       ("sc_dir" "1")
                       ("tz_dis" "1000")
                       ("tz_bjdel" "Y")
                       ("laylst_ht" "nil")
                       ("laylst_user" "nil")
											 ("laylst_info" "nil")
                       ("start_jd" "0.1")
                     )
  ) ; htg_varList 其它全局变量初始化赋值
  (princ)
)
(HT-DefaultValue)

;;***************************************************************
;;=========================缷载主函数============================
;;*************************vvvvvvvvvv****************************

;; 缷载所有旧版本的HiveTools_Lisp
(defun HT-Unload-Tools (/ lst)
	(princ "\n正在卸载已安装的HiveTools_Lisp，请耐心等待！")
	
  ;;只是备份和缷载时用
  (setq htg_preRelatedCad  (vl-registry-read "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurRelatedCad"))   ;;取安装过HiveTools_Lisp的CAD列表
  (setq htg_preInstallDir  (vl-registry-read "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurInstallDir"))   ;;取旧版HiveTools_Lisp的安装路径列表
  (setq htg_preVersion     (vl-registry-read "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurVersion"))      ;;取旧版HiveTools_Lisp的版本号列表
  (setq htg_preInstallTime (vl-registry-read "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurInstallTime"))  ;;取旧版HiveTools_Lisp的安装时间列表
  (if htg_preRelatedCad   (setq htg_preRelatedCad  (read htg_preRelatedCad)))
  (if htg_preInstallDir   (setq htg_preInstallDir  (read htg_preInstallDir)))
  (if htg_preVersion      (setq htg_preVersion     (read htg_preVersion)))
  (if htg_preInstallTime  (setq htg_preInstallTime (read htg_preInstallTime)))

  ;;取当前CAD支持搜索目录环境变量
  (setq lst (HT-StrParse (getenv "ACAD") ";"))


  ;;取旧版HiveTools_Lisp的安装路径(可能有N个路径)，逐个删除
  ;;如果注册表项为空，搜索环境变量是否存在旧版路径
  (if htg_preInstallDir
    (progn
      (mapcar 'HT-RemoveSupportPath htg_preInstallDir) ;移除搜索目录			
      (mapcar 'HT-RemoveTrustedPaths htg_preInstallDir) ;移除受信任目录			      
			;(mapcar '(lambda (dir) (HT-RemoveStartup (strcat dir "\\" "Load_HiveTools_Lisp.lsp"))) htg_preInstallDir) ;移除启动加载			 
    )
  ) ;if 
  ;;确保彻底清除所有旧版路径
  (mapcar '(lambda(x / pos)
             (setq pos (vl-string-search "HiveTools_Lisp" x))
             (if pos
               (progn
                 (HT-RemoveSupportPath x)   ;移除搜索目录
                 (HT-RemoveTrustedPaths x)  ;移除受信任目录
               )
             );if
           );lambda
    lst
  ) ;mapcar
	
  ;;移除所有旧版本号
  (if htg_preVersion
    (progn
      (vl-registry-delete "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurVersion")
      (vl-registry-write  "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurVersion" "")
    )
  )
	(princ "\nHiveTools_Lisp卸载已完成")
  (princ)
)
(HT-Unload-Tools)


;;***************************************************************
;;=========================安装主函数============================
;;*************************vvvvvvvvvv****************************

;;拖入绘图区以安装新版HiveTools_Lisp
(defun HT-Load-Tools ()
  (princ "\n正在进行HiveTools_Lisp全新安装")
  (setq htg_curInstallDir (HT-GetCurrentLoadPath))
  (if (or (null htg_curInstallDir)
        (/= (type htg_curInstallDir) 'STR)
        (= htg_curInstallDir ""))
    (progn
      (princ "\n未获取到安装目录，安装中止。")
      (exit)
    )
  )
  ;(print (strcat "htg_curInstallDir=" htg_curInstallDir))
  (setq htg_curVersion "1.0")

  ;; 确保备份目录存在
  (if (not (findfile (strcat htg_curInstallDir "\\SystemBackup")))
    (vl-mkdir (strcat htg_curInstallDir "\\SystemBackup"))
  )

  (HT-BackupPreVersion)
  (HT-BackupTemplate)
  (HT-BackupGlobalVar)
  (HT-BackupUserPgp "ACAD.pgp" htg_curInstallDir "\\SystemBackup\\PgpBackup")

  ;;备份用户图层至LayersBackup.xls的尾部
  (princ "\n正在备份图层信息，过程稍慢，请耐心等待！")
  (HT-BackupLayers-ToExcelA)

  ;;当前安装时的CAD版本写入注册表
  (setq htg_curInstallCad  (HT-Get-CurrentCADVer))
  (setq htg_curInstallTime (HT-Get-CurrentTime))
  (if htg_preRelatedCad
    (progn
      (setq htg_preRelatedCad (append (vl-remove-if '(lambda (x) (= x htg_curInstallCad)) htg_preRelatedCad) (list htg_curInstallCad)))
      (vl-registry-write "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurRelatedCad" (vl-prin1-to-string htg_preRelatedCad))
    )
    (vl-registry-write "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurRelatedCad" (vl-prin1-to-string (list htg_curInstallCad)))
  )
  (vl-registry-write "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurInstallDir"  (vl-prin1-to-string (list htg_curInstallDir)))
  (vl-registry-write "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurVersion"     (vl-prin1-to-string (list htg_curVersion)))
  (vl-registry-write "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System" "CurInstallTime" (vl-prin1-to-string (list htg_curInstallTime)))

  ;;添加新的搜索路径和信任设置
  (HT-AddSupportPath  htg_curInstallDir nil)	  
  (HT-AddTrustedPaths htg_curInstallDir)	  
  ;(HT-AddStartup (strcat htg_curInstallDir "\\" "Load_HiveTools_Lisp.lsp"));;改走搜索路径配合acad.lsp加载
  (HT-AddPGP)
  (HT-AddTemplate)
  (HT-AddGlobalVar)
  (princ "\n**--") (princ "HiveTools_Lisp ") (princ htg_curVersion) (princ " 已安装成功!--**")
  (princ)
)
(HT-Load-Tools)
(princ)
