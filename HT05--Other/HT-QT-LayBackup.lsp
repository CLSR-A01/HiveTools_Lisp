;; ============================================================================
;; HT-QT-LayBackup
;; 从当前 CAD 文档提取全部图层完整信息，按必备/用户分类排序，
;; 写入 Add_Layers.xls（失败时写 Add_Layers.txt），
;; 同时更新注册表 laylst_ht、laylst_user、laylst_info。
;; ============================================================================
(defun HT-QT-LayBackup (/ htPath file lays getlays obj layn layc laylt laylw layp layd
                        cadLays mand user allInfo x nm nmUp
                        ws used maxRow mandRow userRow curSlots needSlots diff
                        existingLays oldMand oldUser newMand newUser allMand allUser
                        r addr rowData htg_doc rowsCol maxSheetRow endCell endRng
                        excelOk txtOk regOk htNames userNames)
  (vl-load-com)
  (setvar "CMDECHO" 0)
  (setq htg_doc (vla-get-activedocument (vlax-get-acad-object)))
  (vla-startundomark htg_doc)
  (princ "\n--从当前文档中提取图层信息，并更新 Add_Layers 与注册表变量")

  ;; 1. 读取安装目录
  (setq htPath
    (vl-registry-read
      "HKEY_LOCAL_MACHINE\\Software\\HiveTools_Lisp\\System"
      "CurInstallDir"))
  (if htPath (setq htPath (car (read htPath))))

  (if (null htPath)
    (princ "\n未找到 HiveTools_Lisp 安装路径。")
    (progn
      (setq file (strcat htPath "\\Add_Layers.xls"))

      ;; 2. 从当前 CAD 提取全部图层完整信息
      (setq lays (vla-get-Layers htg_doc))
      (setq getlays '())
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
      (setq getlays (reverse getlays))

      ;; 过滤 0、DEFPOINTS、空名、< 开头行
      (setq cadLays '())
      (foreach x getlays
        (setq nm (car x))
        (if (and nm (= (type nm) 'STR))
          (progn
            (setq nm (vl-string-trim " \t\r\n" nm))
            (setq nmUp (strcase nm))
            (if (and (/= nm "")
                     (/= (substr nm 1 1) "<")
                     (/= nmUp "0")
                     (/= nmUp "DEFPOINTS"))
              (setq cadLays (cons x cadLays))
            )
          )
        )
      )
      (setq cadLays (reverse cadLays))

      ;; 3. 分类
      (setq mand '() user '())
      (foreach x cadLays
        (if (HT-IsMandatoryLayer (car x))
          (setq mand (cons x mand))
          (setq user (cons x user))
        )
      )

      ;; 4. 排序：必备在前按编号排序，用户按名称排序
      (setq mand
        (vl-sort mand
          '(lambda (a b) (HT-MandatoryLess (car a) (car b)))))
      (setq user
        (vl-sort user
          '(lambda (a b) (< (strcase (car a)) (strcase (car b))))))

      (setq allInfo (append mand user))

      ;; 5. 写入 Excel（失败则退化 TXT）
      (setq excelOk nil)
      (if (not (and (findfile file) (HT-ExcelLocked-p file)))
        (setq excelOk (HT-OpenExcel file "用户图层" nil))
      )

      (if (not excelOk)
        (progn
          (princ "\nExcel 不可用或打开失败，改用 Add_Layers.txt 备份。")
          ;; ====================================================================
          ;; TXT 备份
          ;; ====================================================================
          (setq txtFile (strcat htPath "\\Add_Layers.txt"))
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
              (foreach x mand
                (write-line (HT-LayerToTxtLine x) out)
              )
              (write-line "\t\t\t\t\t" out)
              (write-line "<<★用户常用图层★>>\t\t\t<<*****此行以上禁止修改*****>>" out)
              (foreach x user
                (write-line (HT-LayerToTxtLine x) out)
              )
              (close out)
              (setq txtOk T)
            )
            (princ "\nAdd_Layers.txt 写入失败。")
          )
        )
        (progn
          ;; ====================================================================
          ;; Excel 备份
          ;; ====================================================================
          (setq ws (vlax-get-property *ExcelApp% "ActiveSheet"))

          ;; A 列真实最后一行
          (setq rowsCol     (vlax-get-property ws "Rows"))
          (setq maxSheetRow (vlax-get-property rowsCol "Count"))
          (setq endCell     (vlax-get-property ws "Range"
                              (strcat "A" (itoa maxSheetRow))))
          (setq endRng      (vl-catch-all-apply
                              'vlax-invoke-method (list endCell "End" -4162)))
          (if (or (null endRng) (vl-catch-all-error-p endRng))
            (setq maxRow 1)
            (setq maxRow (vlax-get-property endRng "Row"))
          )
          (if (or (null maxRow) (< maxRow 1)) (setq maxRow 1))

          ;; 查找标题行
          (setq mandRow nil userRow nil r 1)
          (while (<= r maxRow)
            (setq addr (strcat "A" (itoa r)))
            (setq rowData (HT-GetCellStr ws addr))
            (if (and (null mandRow) (vl-string-search "必备图层" rowData))
              (setq mandRow r))
            (if (and (null userRow) (vl-string-search "用户常用图层" rowData))
              (setq userRow r))
            (setq r (1+ r))
          )

          ;; 没有模板则初始化
          (if (or (null mandRow) (null userRow) (>= mandRow userRow))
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

          ;; 调整必备区行数
          (setq curSlots  (- userRow mandRow 1))
          (setq needSlots (max 1 (length mand)))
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

          ;; 写必备区
          (HT-ClearRange ws (1+ mandRow) (1- userRow))
          (setq r (1+ mandRow))
          (foreach x mand
            (HT-PutCell (strcat "A" (itoa r)) x)
            (setq r (1+ r))
          )

          ;; 清空并写用户区
          (HT-ClearRange ws (1+ userRow) maxRow)
          (setq r (1+ userRow))
          (foreach x user
            (HT-PutCell (strcat "A" (itoa r)) x)
            (setq r (1+ r))
          )

          ;; 取消数据区加粗
          (if (> r (1+ userRow))
            (setq maxRow (max maxRow (1- r)))
          )
          (HT-UnboldRange ws (1+ mandRow) (1- userRow))
          (HT-UnboldRange ws (1+ userRow) maxRow)

          (HT-CloseExcel file)
        )
      )

      ;; 6. 更新注册表
      (setq htNames   (mapcar 'car mand)
            userNames (mapcar 'car user))

      (setq regOk
        (HT-Regedit-WriteVar
          (list
            (list "laylst_ht"   (vl-prin1-to-string htNames))
            (list "laylst_user" (vl-prin1-to-string userNames))
            (list "laylst_info" (vl-prin1-to-string allInfo))
          )
        )
      )

      (if regOk
        (princ "\n--注册表图层信息已更新：laylst_ht / laylst_user / laylst_info。")
        (princ "\n--注册表图层信息写入失败。")
      )
      (princ (strcat "\n--备份完成：必备图层 " (itoa (length mand))
                     " 个，用户图层 " (itoa (length user)) " 个。"))
    )
  )

  (vla-endundomark htg_doc)
  (setvar "CMDECHO" 1)
  (princ)
)