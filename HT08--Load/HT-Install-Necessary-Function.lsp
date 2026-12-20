(vl-load-com)
;;***************************************************************
;;=========================安装必备函数==========================
;;*************************vvvvvvvvvvvv**************************

;;获取当前时间--已加入通用函数库
;;返回"20161129 19:40"
(defun HT-Get-CurrentTime ()
  (menucmd "M=$(edtime,$(getvar,date),YYYYMOD hh:mm)")
)

;;获取当前CAD的ObjectDBX版本号--已加入通用函数库
(defun HT-Get-ObjectDBXVer (/ version)
  (if (>= (setq version (atoi (getvar "acadver"))) 16)
    (strcat "ObjectDBX.AxDbDocument." (itoa version))
  )
)

;;取当前CAD版本号--已加入通用函数库
(defun HT-Get-CurrentCADVer (/ cadVer i lst path pos)
  (setq lst (HT-StrParse (getenv "ACAD") ";"))
  (setq cadVer nil)
  (setq i 0)
  (while (and (null cadVer) (< i (length lst)))
    (setq path (nth i lst))
    (if path
      (cond
        ((setq pos (vl-string-search "autocad" path))
          (setq cadVer (substr path (1+ pos) 12)))
        ((setq pos (vl-string-search "AutoCAD" path))
          (setq cadVer (substr path (1+ pos) 12)))
        (t nil)
      )
    )
    (setq i (1+ i))
  )
  cadVer
)

;;;解析字符串为字符串列表--已加入通用函数库
;;(HT-StrParse "我们/他们" "/") 返回:("我们" "他们")
(defun HT-StrParse  (str delimiter / searchStr str_len return n char)
  (if (null str) (setq str ""))
  (setq searchStr str)
  (setq str_len (strlen searchStr))
  (setq return '())
  (while (> str_len 0)
    (setq n 1)
    (setq char (substr searchStr 1 1))
    (while (and (/= char delimiter) (/= char ""))
      (setq n (1+ n))
      (setq char (substr searchStr n 1))
    )
    (setq return (cons (substr searchStr 1 (1- n)) return))
    (setq searchStr (substr searchStr (1+ n) str_len))
    (setq str_len (strlen searchStr))
  )
  (reverse return)
)

;;反解析字符串列表为字符串--已加入通用函数库
;;(HT-StrUnParse '("我们" "他们") "/") 返回: ("我们/他们")
(defun HT-StrUnParse (Lst delimiter / return)
  (setq return "")
  (foreach str Lst
    (if str
      (setq return (strcat return delimiter str))
    )
  )
  (if (> (strlen return) 0)
    (substr return 2)
    ""
  )
)

;;移除支持文件搜索路径--安装专用
(defun HT-RemoveSupportPath (installDir / sup_lst)
  (if (and installDir (= (type installDir) 'STR) (/= installDir ""))
    (progn
      (setq sup_lst (HT-StrParse (getenv "ACAD") ";"))
      (setq sup_lst (vl-remove "" sup_lst))
      (setq sup_lst
        (vl-remove-if
          '(lambda (x) (= (strcase x) (strcase installDir)))
          sup_lst
        )
      )
      (setenv "ACAD" (HT-StrUnParse sup_lst ";"))
    )
  )
)

;;移除受信任位置--安装专用
(defun HT-RemoveTrustedPaths (installDir / file full_path i key key_lst new_lst new_str get_lst path str)
  (if (and installDir (= (type installDir) 'STR) (/= installDir ""))
    (progn
      (setq path (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\" "Profiles"))
      (setq key_lst (vl-registry-descendents path))
      (foreach key key_lst
        (setq full_path (strcat path "\\" key "\\" "Variables"))
        (setq str (vl-registry-read full_path "TRUSTEDPATHS"))
        (if str
          (progn
            (setq get_lst (HT-StrParse str ";"))
            (setq get_lst (vl-remove "" get_lst))
            (setq new_lst
              (vl-remove-if
                '(lambda (x) (= (strcase x) (strcase installDir)))
                get_lst
              )
            )
            (setq new_str (HT-StrUnParse new_lst ";"))
            (vl-registry-write full_path "TRUSTEDPATHS" new_str)
          )
        )
      )
    )
  )
)


;; 路径规范化：统一分隔符为 \、去首尾空白、转大写
(defun HT-NormPath (p)
  (strcase (vl-string-translate "/" "\\" (vl-string-trim " \t\r\n" p)))
)

;; 取路径中的文件名部分（大写）
(defun HT-PathBaseName (p / norm pos)
  (setq norm (HT-NormPath p))
  (if (setq pos (vl-string-position (ascii "\\") norm nil T))
    (substr norm (+ pos 2))
    norm
  )
)

;; 从启动组中移除--安装专用
;; (HT-RemoveStartup "C:\\YourPath\\YourFile.lsp")
(defun HT-RemoveStartup (fileName / regPath numStr numStartup i val
                          normTarget hasSlash normVal keepList newCount removed)
  (vl-load-com)
  (if (or (null fileName)
        (/= (type fileName) 'STR)
        (= (vl-string-trim " \t\r\n" fileName) ""))
    (progn (princ "\n无效文件名。") (exit))
  )
  (setq regPath
    (strcat
      "HKEY_CURRENT_USER\\"
      (vlax-product-key)
      "\\Profiles\\"
      (getvar "CPROFILE")
      "\\Dialogs\\Appload\\Startup"
    )
  )
  (setq numStr (vl-registry-read regPath "NumStartup"))
  (if (or (null numStr) (= numStr ""))
    (setq numStartup 0)
    (setq numStartup (atoi numStr))
  )
  (if (<= numStartup 0)
    (princ (strcat "\n启动组为空，无需移除: " fileName))
    (progn
      (setq normTarget (HT-NormPath fileName))
      (setq hasSlash   (vl-string-search "\\" normTarget))
      (setq keepList '())
      (setq removed nil)
      (setq i 1)
      (while (<= i numStartup)
        (setq val (vl-registry-read regPath (strcat (itoa i) "Startup")))
        (if (and val (= (type val) 'STR) (/= val ""))
          (progn
            (setq normVal (HT-NormPath val))
            (if (if hasSlash
                  (= normVal normTarget)
                  (= (HT-PathBaseName normVal) normTarget)
                )
              (setq removed T)
              (setq keepList (cons val keepList))
            )
          )
          (setq removed T)
        )
        (setq i (1+ i))
      )
      (setq keepList (reverse keepList))
      (if (not removed)
        (princ (strcat "\n启动组中未找到: " fileName))
        (progn
          (setq newCount (length keepList))
          (setq i 0)
          (foreach item keepList
            (setq i (1+ i))
            (vl-registry-write regPath (strcat (itoa i) "Startup") item)
          )
          (vl-registry-write regPath "NumStartup" (itoa newCount))
          (setq i (1+ newCount))
          (while (<= i numStartup)
            (vl-registry-delete regPath (strcat (itoa i) "Startup"))
            (setq i (1+ i))
          )
          (princ (strcat "\n成功移除: " fileName " (剩余 " (itoa newCount) " 项)"))
        )
      )
    )
  )
  (princ)
)


;;返回拖入绘图区的插件的路径--安装专用
;;返回路径不含最后的反斜杠"\"
(defun HT-GetCurrentLoadPath (/ path pos)
  (setq path htg_initialPrompt) ;htg_initialPrompt变量在HT-Excel-Function的第一行
  (if (wcmatch (strcase path) "*(LOAD \"*")
    (setq pos  (vl-string-search "(LOAD \"" (strcase path))
      path (substr path (+ pos 8) (- (vl-string-search "\")" path) 7 pos))
    )
  )
  (vl-filename-directory (vl-string-translate "/" "\\" path))
)

;;旧版HiveTools_Lisp安装信息备份--安装专用
;;使用前需确定 htg_preRelatedCad、htg_preInstallDir、htg_preVersion已赋值
(defun HT-BackupPreVersion (/ file path)
  (if (or (null htg_curInstallDir)
        (/= (type htg_curInstallDir) 'STR)
        (= htg_curInstallDir ""))
    (princ "\nHT-BackupPreVersion: htg_curInstallDir 为空，跳过。")
    (progn
      (setq path (strcat htg_curInstallDir "\\SystemBackup\\" "PreInfoBackup.txt"))
      (if (findfile path)
        (setq file (open path "a"))
        (setq file (open path "w"))
      )
      (if (not file)
        (princ "\nPreInfoBackup.txt 打开失败，跳过。")
        (progn
          (write-line "旧版缷载及备份时间:" file)
          (write-line "" file)
          (write-line (HT-Get-CurrentTime) file)
          (write-line "" file)
          (if htg_preRelatedCad
            (progn
              (write-line "安装过HiveTools_Lisp的CAD版本:" file)
              (write-line "" file)
              (write-line (vl-prin1-to-string htg_preRelatedCad) file)
              (write-line "" file)
            )
          )
          (if htg_preInstallDir
            (progn
              (write-line "旧版HiveTools_Lisp的安装路径:" file)
              (write-line "" file)
              (write-line (vl-prin1-to-string htg_preInstallDir) file)
              (write-line "" file)
            )
          )
          (if htg_preVersion
            (progn
              (write-line "旧版HiveTools_Lisp的版本号:" file)
              (write-line "" file)
              (write-line (vl-prin1-to-string htg_preVersion) file)
              (write-line "" file)
            )
          )
          (write-line ";*************************" file)
          (write-line "" file)
          (close file)
        )
      )
    )
  )
  (princ)
)

;;备份模板文件，使用本函数前需确定 htg_curInstallDir 变量已赋值--安装专用
(defun HT-BackupTemplate (/ file file1 i key key_lst path path_prefix tplPath)
  (if (or (null htg_curInstallDir)
        (/= (type htg_curInstallDir) 'STR)
        (= htg_curInstallDir ""))
    (princ "\nHT-BackupTemplate: htg_curInstallDir 为空，跳过模板备份。")
    (progn
      (setq path_prefix (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\" "Profiles"))
      (setq key_lst (vl-registry-descendents path_prefix))
      (setq i 0)
      (repeat (length key_lst)
        (setq key (nth i key_lst))
        (setq path (strcat path_prefix "\\" key "\\" "General"))
        (setq tplPath (vl-registry-read path "TemplatePath"))
        (if (and tplPath (= (type tplPath) 'STR) (/= tplPath ""))
          (progn
            (setq file (strcat tplPath "\\" "AAA_HiveTools.dwt"))
            (setq file1 (strcat htg_curInstallDir "\\SystemBackup\\TemplateBackup.dwt"))
            (if (findfile file)
              (progn
                (if (findfile file1) (vl-file-delete file1))
                (if (not (vl-file-copy file file1))
                  (princ (strcat "\n模板备份复制失败: " file1))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (princ)
)

;;备份全局变量--安装专用
;;检查  var_lst  清单是否需要更新
(defun HT-BackupGlobalVar (/ file var_lst path)
  (if (or (null htg_curInstallDir)
        (/= (type htg_curInstallDir) 'STR)
        (= htg_curInstallDir ""))
    (princ "\nHT-BackupGlobalVar: htg_curInstallDir 为空，跳过。")
    (progn
      (setq var_lst (cons "htg_layerList" (mapcar '(lambda(x) (car x)) htg_varList)))
      (setq path (strcat htg_curInstallDir "\\SystemBackup\\" "VarBackup.txt"))
      (setq file (open path "w"))
      (if (not file)
        (princ "\nVarBackup.txt 打开失败，跳过。")
        (progn
          (mapcar '(lambda (x / lst y)
                     (setq y (vl-registry-read
                               "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\Variable" x))
                     (if y
                       (progn
                         (setq lst (vl-princ-to-string (list x y)))
                         (write-line lst file)
                       )
                     )
                   )
            var_lst
          )
          (close file)
        )
      )
    )
  )
  (princ)
)

;;全文备份当前CAD的PGP内容--安装专用
;;确定 htg_curCadVer 已赋值
;;(HT-BackupUserPgp "ACAD.pgp" htg_curInstallDir "\\SystemBackup\\PgpBackup")
;;备份到安装路径下\\SystemBackup\\PgpBackup2007.txt
(defun HT-BackupUserPgp (file saveAsPath fileName / path time txt txt_str vera)
  (if (or (null htg_curInstallDir)
        (/= (type htg_curInstallDir) 'STR)
        (= htg_curInstallDir ""))
    (princ "\nHT-BackupUserPgp: htg_curInstallDir 为空，跳过。")
    (progn
      (setq path (findfile file))
      (if (not path)
        (princ (strcat "\n未找到 PGP 文件，跳过备份: " file))
        (progn
          (setq file (open path "r"))
          (if (not file)
            (princ "\nPGP 文件打开失败，跳过备份。")
            (progn
              (setq txt nil)
              (while (setq txt_str (read-line file))
                (setq txt (append txt (list txt_str)))
              )
              (close file)
              (setq time (HT-Get-CurrentTime))
              (setq time
                (strcat "-"
                  (car (HT-StrParse time " "))
                  (cadr (HT-StrParse time ":"))
                )
              )
              (setq vera (HT-Get-CurrentCADVer))
              (if (and vera (= (type vera) 'STR))
                (setq vera (cadr (HT-StrParse vera " ")))
              )
              (if (or (null vera) (/= (type vera) 'STR) (= vera ""))
                (setq vera "Unknown")
              )
              (setq path (strcat saveAsPath fileName vera time ".txt"))
              (setq file (open path "w"))
              (if file
                (progn
                  (foreach str txt
                    (write-line str file)
                  )
                  (close file)
                  (princ (strcat "\nPGP 已备份到 " path))
                )
                (princ (strcat "\nPGP 备份文件写入失败: " path))
              )
            )
          )
        )
      )
    )
  )
  (princ)
)


;; ============================================================================
;; 辅助：标准化图层名列表 / 读取 TXT 已有图层名
;; ============================================================================
(defun HT-NormLayerList (lst / res)
  (setq res '("0" "DEFPOINTS"))
  (foreach x lst
    (cond
      ((= (type x) 'STR)
        (if (/= (vl-string-trim " \t\r\n" x) "")
          (setq res (cons (strcase (vl-string-trim " \t\r\n" x)) res))
        ))
      ((and (listp x) (car x) (= (type (car x)) 'STR))
        (setq res (cons (strcase (vl-string-trim " \t\r\n" (car x))) res))
      )
    )
  )
  res
)

(defun HT-ReadBackupTxtNames (txtFile / f line s pos nm seen)
  (setq seen '())
  (if (and txtFile (setq f (open txtFile "r")))
    (progn
      (while (setq line (read-line f))
        (setq s (vl-string-trim " \t\r\n" (HT-TrimBOM line)))
        (if (and (/= s "") (/= (substr s 1 1) "<"))
          (progn
            (setq pos (vl-string-search "\t" s))
            (setq nm (if pos (substr s 1 pos) s))
            (setq nm (strcase (vl-string-trim " \t\r\n" nm)))
            (if (/= nm "")
              (setq seen (cons nm seen))
            )
          )
        )
      )
      (close f)
    )
  )
  seen
)

;; ============================================================================
;; TXT 退化备份函数
;; 与 HT-QT-LayBackup 相同的模板表头与分区格式
;; ============================================================================
(defun HT-BackupLayers-ToTxtA (needBackupLays txtFile /
                                out f line lines s pos layName
                                existingLays mandatoryNew userNew mandCount userCount
                                idx mandTitleIdx userMarkIdx headLines midLines tailNonData
                                userMarkLine oldMand userLines seenMand seenUser k nm x)
  (if (null needBackupLays)
    nil
    (progn
      ;; 1. 文件不存在时，创建与 HT-QT-LayBackup 一致的完整模板
      (if (not (findfile txtFile))
        (progn
          (setq out (open txtFile "w"))
          (if out
            (progn
              (write-line "<<★图层格式设置说明：\t\t\t\t\t" out)
              (write-line "<<★本工作表所有单元格格式为文本格式(禁止改为其它数据格式)\t\t\t\t\t" out)
              (write-line "<<★不是图层定义的数据行,请在行首第一个单元格内添加“<”英文字符，列表信息连续输入，中间不要留空行\t\t\t\t\t" out)
              (write-line "<<★如果dwg中已存在要创建的图层，程序将按此表对图层名称以外的特性进行修改\t\t\t\t\t" out)
              (write-line "<<★如果没有安装Excel，程序会通过Add_Layers.txt进行添加，对于手动追加的图层信息，其特性信息之间请不要用空格分隔符，而是用Tab制表符分隔\t\t\t\t\t" out)
              (write-line "<<★本程序只认\"Continuous\"和\"JIS_02_2.0\"这两种线型\t\t\t\t\t" out)
              (write-line "<<★\t\t\t\t\t" out)
              (write-line "<名称>\t颜色\t线型\t线宽（mm）\t打印（Y\\N）\t说明" out)
              (write-line "<\t缺省时程序 默认“白”色\t缺省时程序 默认“CONTINUOUS”线型\t缺省时程序 默认线宽“-3”\t缺省时程序 默认“Y”\t缺省时程序 默认不添加图层说明" out)
              (write-line "<<★ HiveTools_Lisp必备图层★>>\t\t\t\t\t" out)
              (write-line "\t\t\t\t\t" out)
              (write-line "<<★用户常用图层★>>\t\t\t<<*****此行以上禁止修改*****>>" out)
              (close out)
            )
          )
        )
      )
      
      ;; 2. 读取文件全文
      (setq f (open txtFile "r"))
      (if (null f)
        nil
        (progn
          (setq lines '())
          (while (setq line (read-line f))
            (setq lines (append lines (list line)))
          )
          (close f)
          
          ;; 3. 定位标记与已有图层
          (setq existingLays '("0" "DEFPOINTS"))
          (setq mandTitleIdx nil
            userMarkIdx nil
            idx 0)
          (foreach line lines
            (setq s (vl-string-trim " \t\r\n" (HT-TrimBOM line)))
            (if (> (strlen s) 0)
              (progn
                (if (and (null mandTitleIdx)
                      (= (substr s 1 1) "<")
                      (vl-string-search "必备图层" s))
                  (setq mandTitleIdx idx))
                (if (and (null userMarkIdx)
                      (= (substr s 1 1) "<")
                      (vl-string-search "用户常用图层" s))
                  (setq userMarkIdx idx))
                (if (/= (substr s 1 1) "<")
                  (progn
                    (setq pos (vl-string-search "\t" s))
                    (setq layName (if pos (substr s 1 pos) s))
                    (setq layName (strcase (vl-string-trim " \t\r\n" layName)))
                    (if (/= layName "")
                      (setq existingLays (cons layName existingLays)))
                  )
                )
              )
            )
            (setq idx (1+ idx))
          )
          
          ;; 4. 再次去重，分类
          (setq mandatoryNew '()
            userNew '())
          (foreach x needBackupLays
            (setq nm (strcase (vl-string-trim " \t\r\n" (car x))))
            (if (not (member nm existingLays))
              (if (HT-IsMandatoryLayer nm)
                (setq mandatoryNew (cons x mandatoryNew))
                (setq userNew (cons x userNew))
              )
            )
          )
          (setq mandatoryNew (reverse mandatoryNew)
            userNew (reverse userNew)
            mandCount (length mandatoryNew)
            userCount (length userNew))
          
          (if (= 0 mandCount userCount)
            (princ "\n没有新图层需要备份！")
            (progn
              ;; 5. 按区重建
              (if (and mandTitleIdx userMarkIdx (< mandTitleIdx userMarkIdx))
                (progn
                  (setq headLines '() k 0)
                  (while (<= k mandTitleIdx)
                    (setq headLines (append headLines (list (nth k lines))))
                    (setq k (1+ k))
                  )
                  
                  (setq midLines '()
                    oldMand '()
                    userLines '()
                    seenMand '()
                    seenUser '())
                  (setq k (1+ mandTitleIdx))
                  (while (< k userMarkIdx)
                    (setq line (nth k lines))
                    (setq nm (HT-TxtRowName line))
                    (if nm
                      (if (HT-IsMandatoryLayer nm)
                        (if (not (member nm seenMand))
                          (progn
                            (setq seenMand (cons nm seenMand))
                            (setq oldMand (cons (cons nm line) oldMand))
                          )
                        )
                        (if (not (member nm seenUser))
                          (progn
                            (setq seenUser (cons nm seenUser))
                            (setq userLines (append userLines (list line)))
                          )
                        )
                      )
                      (setq midLines (append midLines (list line)))
                    )
                    (setq k (1+ k))
                  )
                  
                  (setq userMarkLine (nth userMarkIdx lines))
                  (setq tailNonData '())
                  (setq k (1+ userMarkIdx))
                  (while (< k (length lines))
                    (setq line (nth k lines))
                    (setq nm (HT-TxtRowName line))
                    (if nm
                      (if (HT-IsMandatoryLayer nm)
                        (if (not (member nm seenMand))
                          (progn
                            (setq seenMand (cons nm seenMand))
                            (setq oldMand (cons (cons nm line) oldMand))
                          )
                        )
                        (if (not (member nm seenUser))
                          (progn
                            (setq seenUser (cons nm seenUser))
                            (setq userLines (append userLines (list line)))
                          )
                        )
                      )
                      (setq tailNonData (append tailNonData (list line)))
                    )
                    (setq k (1+ k))
                  )
                  
                  (foreach x mandatoryNew
                    (setq nm (strcase (vl-string-trim " \t\r\n" (car x))))
                    (if (not (member nm seenMand))
                      (progn
                        (setq seenMand (cons nm seenMand))
                        (setq oldMand (cons (cons (car x) (HT-LayerToTxtLine x)) oldMand))
                      )
                    )
                  )
                  
                  (setq oldMand
                    (vl-sort oldMand
                      '(lambda (a b) (HT-MandatoryLess (car a) (car b)))))
                  (setq oldMand (reverse oldMand))
                  
                  (foreach x userNew
                    (setq nm (strcase (vl-string-trim " \t\r\n" (car x))))
                    (if (not (member nm seenUser))
                      (progn
                        (setq seenUser (cons nm seenUser))
                        (setq userLines (append userLines (list (HT-LayerToTxtLine x))))
                      )
                    )
                  )
                  
                  (setq lines
                    (append
                      headLines
                      (mapcar 'cdr oldMand)
                      midLines
                      (list userMarkLine)
                      userLines
                      tailNonData
                    )
                  )
                )
                ;; 找不到标记时兜底追加
                (progn
                  (setq mandatoryNew
                    (vl-sort mandatoryNew
                      '(lambda (a b) (HT-MandatoryLess (car a) (car b)))))
                  (foreach x mandatoryNew
                    (setq lines (append lines (list (HT-LayerToTxtLine x)))))
                  (foreach x userNew
                    (setq lines (append lines (list (HT-LayerToTxtLine x)))))
                )
              )
              
              ;; 6. 写回
              (setq out (open txtFile "w"))
              (if out
                (progn
                  (foreach line lines
                    (write-line line out)
                  )
                  (close out)
                  (princ (strcat "\n已备份到 " txtFile
                           "（新增必备 " (itoa mandCount)
                           "，新增用户 " (itoa userCount) "）"))
                  T
                )
                nil
              )
            )
          )
        )
      )
    )
  )
)


;; ============================================================================
;; 主函数：从 TemplateBackup.dwt 提取图层并备份到 LayersBackup.xls
;; Excel 不可用/失败时自动退化到 LayersBackup.txt
;; ============================================================================
(defun HT-BackupLayers-ToExcelA (/ dwtFile xlsFile txtFile ecell# getlays
                                  layc layd laylt laylw layn layp lays
                                  needBackupLays put$ puta$ putb# range@ scell#
                                  htg_acad htg_doc_dbx obj
                                  existingLays oldMand oldUser newMand newUser
                                  allMand allUser mandRow userRow maxRow curSlots needSlots diff
                                  r nm nmUp rowData ws isNewFile
                                  rowsCol maxSheetRow endCell endRng
                                  excelOk initOk dbxVer)
  (vl-load-com)
  (if (or (null htg_curInstallDir)
        (/= (type htg_curInstallDir) 'STR)
        (= htg_curInstallDir ""))
    (progn
      (princ "\n安装目录为空，跳过图层备份。")
      (setq *TemplateModify nil)
    )
    (progn
      (setq dwtFile (strcat htg_curInstallDir "\\SystemBackup\\TemplateBackup.dwt"))
      (setq xlsFile (strcat htg_curInstallDir "\\SystemBackup\\LayersBackup.xls"))
      (setq txtFile (strcat htg_curInstallDir "\\SystemBackup\\LayersBackup.txt"))
      
      (if (not (findfile dwtFile))
        (progn
          (print "备份模板文件 TemplateBackup.dwt 不存在！")
          (setq *TemplateModify nil)
        )
        (progn
          ;; 1. ObjectDBX 读取 DWT 图层
          (setq getlays '())
          (setq dbxVer (HT-Get-ObjectDBXVer))
          (if (null dbxVer)
            (progn
              (princ "\n当前 CAD 版本不支持 ObjectDBX，跳过图层提取。")
              (setq *TemplateModify nil)
            )
            (progn
              (setq htg_acad (vlax-get-acad-object))
              (setq htg_doc_dbx
                (vl-catch-all-apply
                  'vla-getinterfaceobject
                  (list htg_acad dbxVer)))
              (if (or (null htg_doc_dbx) (vl-catch-all-error-p htg_doc_dbx))
                (progn
                  (princ "\n创建 ObjectDBX 对象失败，跳过图层提取。")
                  (setq *TemplateModify nil)
                )
                (progn
                  (vl-catch-all-apply 'vla-open (list htg_doc_dbx dwtFile))
                  (setq lays (vl-catch-all-apply 'vla-get-Layers (list htg_doc_dbx)))
                  (if (and lays (not (vl-catch-all-error-p lays)))
                    (vlax-for obj lays
                      (setq layn  (vla-get-Name obj)
                        layc  (itoa (vla-get-Color obj))
                        laylt (vla-get-Linetype obj)
                        laylw (itoa (vla-get-Lineweight obj)))
                      (if (= (vl-princ-to-string (vla-get-Plottable obj)) ":vlax-true")
                        (setq layp "Y")
                        (setq layp "N"))
                      (setq layd (vla-get-Description obj))
                      (if (/= (type layd) 'STR) (setq layd ""))
                      (setq getlays (cons (list layn layc laylt laylw layp layd) getlays))
                    )
                  )
                  (vl-catch-all-apply 'vla-SaveAs (list htg_doc_dbx dwtFile))
                  (vl-catch-all-apply 'vlax-release-object (list htg_doc_dbx))
                  (gc)
                )
              )
            )
          )
          (setq getlays (reverse getlays))
          
          ;; 2. 去重基础：htg_preLayerList + 已存在备份文件
          (setq existingLays (HT-NormLayerList htg_preLayerList))
          (if (findfile xlsFile)
            (progn
              (setq excelOk (HT-OpenExcel xlsFile "用户图层" nil))
              (if excelOk
                (progn
                  (setq ws (vlax-get-property *ExcelApp% "ActiveSheet"))
                  (setq rowsCol (vlax-get-property ws "Rows"))
                  (setq maxSheetRow (vlax-get-property rowsCol "Count"))
                  (setq endCell (vlax-get-property ws "Range" (strcat "A" (itoa maxSheetRow))))
                  (setq endRng (vl-catch-all-apply 'vlax-invoke-method (list endCell "End" -4162)))
                  (if (or (null endRng) (vl-catch-all-error-p endRng))
                    (setq maxRow 1)
                    (setq maxRow (vlax-get-property endRng "Row"))
                  )
                  (setq r 1)
                  (while (<= r maxRow)
                    (setq nm (HT-GetCellStr ws (strcat "A" (itoa r))))
                    (if (and (/= nm "") (/= (substr nm 1 1) "<"))
                      (setq existingLays (cons (strcase nm) existingLays)))
                    (setq r (1+ r))
                  )
                  (HT-CloseExcel nil)
                )
              )
            )
          )
          (if (findfile txtFile)
            (setq existingLays (append existingLays (HT-ReadBackupTxtNames txtFile)))
          )
          
          ;; 3. 精确过滤
          (setq needBackupLays
            (vl-remove-if
              '(lambda (x)
                 (member (strcase (vl-string-trim " \t\r\n" (car x))) existingLays))
              getlays))
          
          (if (null needBackupLays)
            (progn
              (princ "\n没有新图层需要备份！")
              (setq *TemplateModify nil)
            )
            (progn
              ;; 4. 分类：ZMR_ 必备，其余用户
              (setq newMand '() newUser '())
              (foreach x needBackupLays
                (if (HT-IsMandatoryLayer (car x))
                  (setq newMand (cons x newMand))
                  (setq newUser (cons x newUser))
                )
              )
              (setq newMand (reverse newMand)
                newUser (reverse newUser))
              
              ;; 5. 优先 Excel
              (setq excelOk nil)
              (if (not (and (findfile xlsFile) (HT-ExcelLocked-p xlsFile)))
                (setq excelOk (HT-OpenExcel xlsFile "用户图层" nil))
              )
              
              (if (not excelOk)
                (progn
                  (princ "\nExcel 不可用或打开失败，改用 LayersBackup.txt 备份。")
                  (if (HT-BackupLayers-ToTxtA needBackupLays txtFile)
                    (setq *TemplateModify T)
                    (setq *TemplateModify nil)
                  )
                )
                (progn
                  (setq ws (vlax-get-property *ExcelApp% "ActiveSheet"))
                  (setq isNewFile (not (findfile xlsFile)))
                  
                  (setq rowsCol (vlax-get-property ws "Rows"))
                  (setq maxSheetRow (vlax-get-property rowsCol "Count"))
                  (setq endCell (vlax-get-property ws "Range" (strcat "A" (itoa maxSheetRow))))
                  (setq endRng (vl-catch-all-apply 'vlax-invoke-method (list endCell "End" -4162)))
                  (if (or (null endRng) (vl-catch-all-error-p endRng))
                    (setq maxRow 1)
                    (setq maxRow (vlax-get-property endRng "Row"))
                  )
                  (setq mandRow nil userRow nil r 1)
                  (while (<= r maxRow)
                    (setq rowData (HT-GetCellStr ws (strcat "A" (itoa r))))
                    (if (and (null mandRow) (vl-string-search "必备图层" rowData))
                      (setq mandRow r))
                    (if (and (null userRow) (vl-string-search "用户常用图层" rowData))
                      (setq userRow r))
                    (setq r (1+ r))
                  )
                  
                  (if (or isNewFile (null mandRow) (null userRow) (>= mandRow userRow))
                    (progn
                      (HT-PutCell "A1" '("<<★图层格式设置说明："))
                      (HT-PutCell "A2" '("<<★本工作表所有单元格格式为文本格式(禁止改为其它数据格式)"))
                      (HT-PutCell "A3" '("<<★不是图层定义的数据行,请在行首第一个单元格内添加“<”英文字符，列表信息连续输入，中间不要留空行"))
                      (HT-PutCell "A4" '("<<★如果dwg中已存在要创建的图层，程序将按此表对图层名称以外的特性进行修改"))
                      (HT-PutCell "A5" '("<<★如果没有安装Excel，程序会通过Add_Layers.txt进行添加，对于手动追加的图层信息，其特性信息之间请不要用空格分隔符，而是用Tab制表符分隔"))
                      (HT-PutCell "A6" '("<<★本程序只认\"Continuous\"和\"JIS_02_2.0\"这两种线型"))
                      (HT-PutCell "A7" '("<<★"))
                      (HT-PutCell "A8" '("<名称>" "颜色" "线型" "线宽（mm）" "打印（Y\\N）" "说明"))
                      (HT-PutCell "A9" '("<" "缺省时程序 默认“白”色" "缺省时程序 默认“CONTINUOUS”线型" "缺省时程序 默认线宽“-3”" "缺省时程序 默认“Y”" "缺省时程序 默认不添加图层说明"))
                      (HT-PutCell "A10" '("<<★ HiveTools_Lisp必备图层★>>"))
                      (HT-PutCell "A12" '("<<★用户常用图层★>>" "" "" "<<*****此行以上禁止修改*****>>"))
                      (setq mandRow 10 userRow 12 maxRow 12)
                    )
                  )
                  
                  (setq oldMand '() oldUser '())
                  (setq r (1+ mandRow))
                  (while (< r userRow)
                    (setq rowData (HT-GetRowData ws r))
                    (setq nm (car rowData))
                    (if (and (/= nm "") (/= (substr nm 1 1) "<"))
                      (progn
                        (setq nmUp (strcase nm))
                        (if (HT-IsMandatoryLayer nmUp)
                          (setq oldMand (cons rowData oldMand))
                          (setq oldUser (cons rowData oldUser)))
                      )
                    )
                    (setq r (1+ r))
                  )
                  (setq r (1+ userRow))
                  (while (<= r maxRow)
                    (setq rowData (HT-GetRowData ws r))
                    (setq nm (car rowData))
                    (if (and (/= nm "") (/= (substr nm 1 1) "<"))
                      (progn
                        (setq nmUp (strcase nm))
                        (if (HT-IsMandatoryLayer nmUp)
                          (setq oldMand (cons rowData oldMand))
                          (setq oldUser (cons rowData oldUser)))
                      )
                    )
                    (setq r (1+ r))
                  )
                  (setq oldMand (reverse oldMand)
                    oldUser (reverse oldUser))
                  
                  (setq allMand (append oldMand newMand))
                  (setq allMand
                    (vl-sort allMand
                      '(lambda (a b) (HT-MandatoryLess (car a) (car b)))))
                  (setq allUser (append oldUser newUser))
                  
                  (setq curSlots  (- userRow mandRow 1))
                  (setq needSlots (max 1 (length allMand)))
                  (if (> needSlots curSlots)
                    (progn
                      (setq diff (- needSlots curSlots))
                      (HT-InsertRows ws userRow diff)
                      (setq userRow (+ userRow diff)
                        maxRow  (+ maxRow diff))
                    )
                    (if (< needSlots curSlots)
                      (progn
                        (setq diff (- curSlots needSlots))
                        (HT-DeleteRows ws (+ mandRow 1 needSlots) diff)
                        (setq userRow (- userRow diff)
                          maxRow  (- maxRow diff))
                      )
                    )
                  )
                  
                  (HT-ClearRange ws (1+ mandRow) (1- userRow))
                  (setq r (1+ mandRow))
                  (foreach x allMand
                    (HT-PutCell (strcat "A" (itoa r)) x)
                    (setq r (1+ r))
                  )
                  
                  (HT-ClearRange ws (1+ userRow) maxRow)
                  (setq r (1+ userRow))
                  (foreach x allUser
                    (HT-PutCell (strcat "A" (itoa r)) x)
                    (setq r (1+ r))
                  )
                  
                  (if (> r (1+ userRow))
                    (setq maxRow (max maxRow (1- r)))
                  )
                  (HT-UnboldRange ws (1+ mandRow) (1- userRow))
                  (HT-UnboldRange ws (1+ userRow) maxRow)
                  
                  (HT-CloseExcel xlsFile)
                  (setq *TemplateModify T)
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)


;;添加支持文件搜索路径--安装专用
;;第二个参数如果为真, 插最前，否则插最后
(defun HT-AddSupportPath (installDir isFirst / sup_lst)
  (if (and installDir (= (type installDir) 'STR) (/= installDir ""))
    (progn
      (HT-RemoveSupportPath installDir)
      (setq sup_lst (HT-StrParse (getenv "ACAD") ";"))
      (setq sup_lst (vl-remove "" sup_lst))
      (if isFirst
        (setq sup_lst (cons installDir sup_lst))
        (setq sup_lst (append sup_lst (list installDir)))
      )
      (setenv "ACAD" (HT-StrUnParse sup_lst ";"))
    )
  )
)

;;添加受信任位置--安装专用
(defun HT-AddTrustedPaths (loadpath$ / file i key key_lst new_lst new_str get_lst path str)
  (if (or (null loadpath$)
        (/= (type loadpath$) 'STR)
        (= (vl-string-trim " \t\r\n" loadpath$) ""))
    (princ "\n受信任路径为空，跳过。")
    (progn
      (setq path (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\" "Profiles"))
      (setq key_lst (vl-registry-descendents path))
      (setq i 0)
      (repeat (length key_lst)
        (setq key (nth i key_lst))
        (setq path (strcat path "\\" key "\\" "Variables"))
        (setq str (vl-registry-read path "TRUSTEDPATHS"))
        (if str
          (progn
            (setq get_lst (HT-StrParse str ";"))
            (setq get_lst (vl-remove "" get_lst))
            (setq new_lst
              (append
                (vl-remove-if
                  '(lambda (x) (= (strcase x) (strcase loadpath$)))
                  get_lst
                )
                (list loadpath$)
              )
            )
            (setq new_str (HT-StrUnParse new_lst ";"))
            (vl-registry-write path "TRUSTEDPATHS" new_str)
          )
        )
        (setq path (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\" "Profiles"))
        (setq i (1+ i))
      )
    )
  )
)


;; ============================================================================
;; PGP 辅助函数
;; ============================================================================

(defun HT-PGP-Trim (s)
  (if s (vl-string-trim " \t\r\n" s) "")
)

;; 解析一行 PGP，返回 (快捷键 命令)；非快捷键行返回 nil
;; 支持逗号分隔和制表符分隔
(defun HT-PGP-ParseLine (line / s pos key cmd)
  (setq s (HT-PGP-Trim line))
  (if (or (= s "") (= (substr s 1 1) ";"))
    nil
    (progn
      (setq pos (vl-string-search "," s))
      (if (null pos) (setq pos (vl-string-search "\t" s)))
      (if pos
        (progn
          (setq key (HT-PGP-Trim (substr s 1 pos)))
          (setq cmd (HT-PGP-Trim (substr s (+ pos 2))))
          (if (and (/= key "") (/= cmd ""))
            (list key cmd)
            nil
          )
        )
        nil
      )
    )
  )
)

(defun HT-PGP-ReadLines (file / f line lst)
  (setq lst '())
  (if (and file (setq f (open file "r")))
    (progn
      (while (setq line (read-line f))
        (setq lst (append lst (list line)))
      )
      (close f)
    )
  )
  lst
)

;; 建立 快捷键 -> (快捷键原文 命令原文 命令大写) 的映射，只用于冲突报告
(defun HT-PGP-BuildKeyMap (lines / map rec keyOrig cmdOrig keyN cmdN)
  (setq map '())
  (foreach line lines
    (if (setq rec (HT-PGP-ParseLine line))
      (progn
        (setq keyOrig (HT-PGP-Trim (car rec))
					cmdOrig (HT-PGP-Trim (cadr rec))
					keyN    (strcase keyOrig)
					cmdN    (strcase cmdOrig))
        (if (not (assoc keyN map))
          (setq map (cons (list keyN keyOrig cmdOrig cmdN) map))
        )
      )
    )
  )
  map
)

;; ============================================================================
;; 添加 PGP 设置
;; 规则：
;; 1. 优先读取当前安装目录下的 Add_PGP.pgp，避免 findfile 找到旧版
;; 2. 删除 ACAD.pgp 中所有旧 HiveTools_Lisp_Start ~ HiveTools_Lisp_End 段
;; 3. 把 Add_PGP.pgp 内容作为一个新段插入原位置；没有旧段则追加到末尾
;; 4. 不与外部快捷键冲突过滤，全部写入
;; 5. 外部快捷键冲突只打印对照表，供用户自行处理
;; ============================================================================

(defun HT-AddPGP (/ addFile pgpFile addLines pgpLines cleanAdd newBlock
									 outsideLines firstPos inBlock su i
									 newMap outMap conflicts item keyN keyO cmdO cmdN old
									 result out)
	
  (setvar "CMDECHO" 0)
	
  ;; 1. 优先当前安装目录的 Add_PGP.pgp
  (setq addFile nil)
  (if (and htg_curInstallDir
        (= (type htg_curInstallDir) 'STR)
        (/= htg_curInstallDir ""))
    (progn
      (setq addFile (strcat htg_curInstallDir "\\Add_PGP.pgp"))
      (if (not (findfile addFile))
        (setq addFile nil)
      )
    )
  )
  (if (null addFile)
    (setq addFile (findfile "Add_PGP.pgp"))
  )
	
  (setq pgpFile (findfile "ACAD.pgp"))
	
  (if (or (null addFile) (null pgpFile))
    (princ (strcat "\nAdd_PGP.pgp 或 ACAD.pgp 未找到，跳过 PGP 更新。"
						 "\n  Add_PGP.pgp=" (if addFile addFile "nil")
						 "\n  ACAD.pgp=" (if pgpFile pgpFile "nil")))
    (progn
      (princ (strcat "\nPGP 源文件: " addFile))
      (princ (strcat "\nPGP 目标文件: " pgpFile))
			
      (setq addLines (HT-PGP-ReadLines addFile))
      (setq pgpLines (HT-PGP-ReadLines pgpFile))
			
      (if (or (null addLines) (null pgpLines))
        (princ "\nPGP 文件读取失败，跳过 PGP 更新。")
        (progn
					
          ;; 2. 清洗 Add_PGP.pgp：去掉它自身可能带的 Start/End 标记
          (setq cleanAdd '())
          (foreach line addLines
            (setq su (strcase (HT-PGP-Trim line)))
            (if (and (/= su ";;HIVETOOLS_LISP_START")
                  (/= su ";;HIVETOOLS_LISP_END"))
              (setq cleanAdd (append cleanAdd (list line)))
            )
          )
					
          ;; 组装唯一的新插件段
          (setq newBlock
            (append
              (list ";;HiveTools_Lisp_Start")
              cleanAdd
              (list ";;HiveTools_Lisp_End")
            )
          )
					
          ;; 3. 删除 ACAD.pgp 中所有旧插件段
          ;;    支持多个旧段，防止之前装坏留下多份
          (setq outsideLines '()
            firstPos nil
            inBlock nil)
          (foreach line pgpLines
            (setq su (strcase (HT-PGP-Trim line)))
            (cond
              ((= su ";;HIVETOOLS_LISP_START")
								(if (null firstPos)
									(setq firstPos (length outsideLines))
								)
								(setq inBlock T)
              )
              ((= su ";;HIVETOOLS_LISP_END")
								(setq inBlock nil)
              )
              (inBlock
								nil
              )
              (t
								(setq outsideLines (append outsideLines (list line)))
              )
            )
          )
					
          (if (null firstPos)
            (setq firstPos (length outsideLines))
          )
          (setq firstPos (min firstPos (length outsideLines)))
					
          ;; 4. 冲突报告：只比较新段快捷键与旧文件（旧段以外）的快捷键
          (setq newMap (HT-PGP-BuildKeyMap cleanAdd))
          (setq outMap (HT-PGP-BuildKeyMap outsideLines))
          (setq conflicts '())
					
          (foreach item newMap
            (setq keyN (nth 0 item)
              keyO (nth 1 item)
              cmdO (nth 2 item)
              cmdN (nth 3 item))
            (if (setq old (assoc keyN outMap))
              (if (/= cmdN (nth 3 old))
                (setq conflicts
                  (cons
                    (strcat keyO " -> " cmdO "  [原: " (nth 2 old) "]")
                    conflicts
                  )
                )
              )
            )
          )
					
          ;; 5. 重建 ACAD.pgp：旧段前 + 新段 + 旧段后
          (setq result '()
            i 0)
          (foreach line outsideLines
            (if (= i firstPos)
              (setq result (append result newBlock))
            )
            (setq result (append result (list line)))
            (setq i (1+ i))
          )
          (if (= i firstPos)
            (setq result (append result newBlock))
          )
					
          ;; 6. 写回
          (setq out (open pgpFile "w"))
          (if (not out)
            (princ "\nACAD.pgp 写入失败，快捷键未更新。")
            (progn
              (foreach line result
                (write-line line out)
              )
              (close out)
							
              (princ (strcat "\n**--PGP 已更新，插件段已替换为唯一一份，共 "
											 (itoa (length cleanAdd)) " 行。"))
							
              ;; 7. 打印冲突对照表，不阻止写入
              (if conflicts
                (progn
                  (princ "\n**--与现有 ACAD.pgp 存在快捷键冲突（请自行处理）:")
                  (foreach s (reverse conflicts)
                    (princ (strcat "\n    " s))
                  )
                )
                (princ "\n**--未发现与现有 ACAD.pgp 的快捷键冲突。")
              )
            )
          )
        )
      )
    )
  )
	
  (setvar "RE-INIT" 16)
  (setvar "CMDECHO" 1)
  (princ)
)

;;添加新的模板文件--安装专用
(defun HT-AddTemplate (/ file i key key_lst path path_prefix srcFile tplPath
												srcNorm fileNorm tplDir copied)
  ;; 1. 优先当前安装目录下的 AAA_HiveTools.dwt，避免 findfile 找到旧版
  (setq srcFile nil)
  (if (and htg_curInstallDir
        (= (type htg_curInstallDir) 'STR)
        (/= htg_curInstallDir ""))
    (progn
      (setq srcFile (strcat htg_curInstallDir "\\AAA_HiveTools.dwt"))
      (if (not (findfile srcFile))
        (setq srcFile nil)
      )
    )
  )
  (if (null srcFile)
    (setq srcFile (findfile "AAA_HiveTools.dwt"))
  )
	
  (if (not srcFile)
    (princ "\n未找到 AAA_HiveTools.dwt，跳过模板添加。")
    (progn
      (princ (strcat "\n模板源文件: " srcFile))
      (setq srcNorm (strcase (vl-string-translate "/" "\\" srcFile)))
			
      (setq path_prefix
        (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\" "Profiles"))
      (setq key_lst (vl-registry-descendents path_prefix))
      (setq i 0)
      (repeat (length key_lst)
        (setq key (nth i key_lst))
        (setq path (strcat path_prefix "\\" key "\\" "General"))
        (setq tplPath (vl-registry-read path "TemplatePath"))
        (if (and tplPath (= (type tplPath) 'STR) (/= tplPath ""))
          (progn
            ;; 规范化目录，去掉尾部 \ 或 /
            (setq tplDir (vl-string-right-trim "\\/" tplPath))
            (if (not (vl-file-directory-p tplDir))
              (princ (strcat "\n模板目录不存在: " tplDir))
              (progn
                (setq file (strcat tplDir "\\" "AAA_HiveTools.dwt"))
                (setq fileNorm (strcase (vl-string-translate "/" "\\" file)))
                (if (= fileNorm srcNorm)
                  (princ (strcat "\n模板源与目标相同，跳过: " file))
                  (progn
                    (if (findfile file)
                      (if (not (vl-file-delete file))
                        (princ (strcat "\n旧模板删除失败(可能被占用): " file))
                      )
                    )
                    (setq copied (vl-file-copy srcFile file))
                    (if copied
                      (princ (strcat "\n模板已更新: " file))
                      (princ (strcat "\n模板复制失败: " file))
                    )
                  )
                )
              )
            )
          )
          (princ (strcat "\n配置 " key " 未读取到 TemplatePath，跳过。"))
        )
        (setq i (1+ i))
      )
    )
  )
  (princ)
)


;; 添加进启动组--安装专用
;; (HT-AddStartup "C:\\YourPath\\YourFile.lsp")
;; 经测试写入注册表成功，但CAD的加载窗口下没有显示，关闭CAD后注册表随即被复原，弃用此函数
(defun HT-AddStartup (lsp_filePath / basePath dialogsPath apploadPath regPath
                       numStr numStartup i existing found nextIndex r1 r2)
  (if (or (null lsp_filePath)
        (/= (type lsp_filePath) 'STR)
        (= (vl-string-trim " \t\r\n" lsp_filePath) ""))
    (progn (princ "\n启动文件路径为空，跳过。") (exit))
  )
  (setq basePath
    (strcat
      "HKEY_CURRENT_USER\\"
      (vlax-product-key)
      "\\Profiles\\"
      (getvar "CPROFILE")
    )
  )
  (setq dialogsPath (strcat basePath "\\Dialogs"))
  (setq apploadPath (strcat dialogsPath "\\Appload"))
  (setq regPath     (strcat apploadPath "\\Startup"))
  
  (if (null (vl-registry-descendents dialogsPath))
    (vl-registry-write dialogsPath "" "")
  )
  (if (null (vl-registry-descendents apploadPath))
    (vl-registry-write apploadPath "" "")
  )
  (if (null (vl-registry-descendents regPath))
    (vl-registry-write regPath "" "")
  )
  
  (setq numStr (vl-registry-read regPath "NumStartup"))
  (if (or (null numStr) (= numStr ""))
    (setq numStartup 0)
    (setq numStartup (atoi numStr))
  )
  
  (setq found nil)
  (setq i 1)
  (while (and (not found) (<= i numStartup))
    (setq existing (vl-registry-read regPath (strcat (itoa i) "Startup")))
    (if (and existing (= (type existing) 'STR)
          (equal
            (strcase (vl-string-translate "/" "\\" existing))
            (strcase (vl-string-translate "/" "\\" lsp_filePath))
          ))
      (setq found T)
    )
    (setq i (1+ i))
  )
  
  (if found
    (princ (strcat "\n文件已在启动组中: " lsp_filePath))
    (progn
      (setq nextIndex (1+ numStartup))
      (setq r1 (vl-registry-write regPath (strcat (itoa nextIndex) "Startup") lsp_filePath))
      (setq r2 (vl-registry-write regPath "NumStartup" (itoa nextIndex)))
      (princ (strcat "\nregPath=" regPath))
      (princ (strcat "\n写入 " (itoa nextIndex) "Startup 返回: " (vl-prin1-to-string r1)))
      (princ (strcat "\n写入 NumStartup 返回: " (vl-prin1-to-string r2)))
      (if (and r1 r2)
        (princ (strcat "\n成功添加: " lsp_filePath " 到启动组 (序号 " (itoa nextIndex) ")"))
        (princ (strcat "\n写入启动组失败: " lsp_filePath))
      )
    )
  )
  (princ)
)

;;安装时向注册表添加/更新全局变量--安装专用
(defun HT-AddGlobalVar (/ layerList regkey_lst)
  (setq regkey_lst (vl-registry-descendents "HKEY_LOCAL_MACHINE\\SOFTWARE\\"))
  (if (vl-remove-if-not '(lambda (x) (= x "HiveTools_Lisp")) regkey_lst)
    nil
    (progn
      (vl-registry-write "HKEY_LOCAL_MACHINE\\SOFTWARE\\HiveTools_Lisp" "" "")
      (vl-registry-write "HKEY_LOCAL_MACHINE\\SOFTWARE\\HiveTools_Lisp\\System" "" "")
      (vl-registry-write "HKEY_LOCAL_MACHINE\\SOFTWARE\\HiveTools_Lisp\\Variable" "" "")
    )
  )
  
  (setq layerList (vl-prin1-to-string htg_layerList))
  (vl-registry-write "HKEY_LOCAL_MACHINE\\SOFTWARE\\HiveTools_Lisp\\Variable" "laylst_ht" layerList)
  
  (mapcar '(lambda (x / key value)
             (setq key (car x))
             (setq value (cadr x))
             (if (null (vl-registry-read "HKEY_LOCAL_MACHINE\\SOFTWARE\\HiveTools_Lisp\\Variable" key))
               (vl-registry-write "HKEY_LOCAL_MACHINE\\SOFTWARE\\HiveTools_Lisp\\Variable" key value)
             )
           )
    htg_varList
  )
  (princ "\n--全局变量注册/更新成功(已保留用户设置)！--**")
  (princ)
)


;;*************************^^^^^^^^^^^^**************************
;;=========================安装必备函数==========================
;;***************************************************************