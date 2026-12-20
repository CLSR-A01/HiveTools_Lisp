;;lsp文件合并时是按ascii码排序的，若有新文件加入，请确保获取lastprompt的语句出现在合并文件的最顶端
(vl-load-com)
(print) ;; 退出 load 回显状态，使 lastprompt 能捕获到 LOAD 语句
(setq htg_initialPrompt (getvar "lastprompt")) 
;;(print (strcat "htg_initialPrompt=" htg_initialPrompt))

;; ============================================================================
;; 1. 基础辅助函数
;; ============================================================================

(defun HT-TrimBOM (s)
  (if (and (>= (strlen s) 3)
        (= (ascii (substr s 1 1)) 239)
        (= (ascii (substr s 2 1)) 187)
        (= (ascii (substr s 3 1)) 191))
    (substr s 4)
    s
  )
)


;; 检查文件头是否为合法 Excel（OLE2 .xls 或 ZIP .xlsx）
(defun HT-IsExcelFileHeader (path / f c1 c2 c3 c4 c5 c6 c7 c8)
  (if (and path (setq f (open path "r")))
    (progn
      (setq c1 (read-char f) c2 (read-char f) c3 (read-char f) c4 (read-char f)
        c5 (read-char f) c6 (read-char f) c7 (read-char f) c8 (read-char f))
      (close f)
      (or
        ;; .xlsx: PK..
        (and (= c1 80) (= c2 75) (= c3 3) (= c4 4))
        ;; .xls: D0 CF 11 E0 A1 B1 1A E1
        (and (= c1 208) (= c2 207) (= c3 17) (= c4 224)
          (= c5 161) (= c6 177) (= c7 26) (= c8 225))
      )
    )
    nil
  )
)

;; 只有 ZMR_ 开头是必备图层
(defun HT-IsMandatoryLayer (name / s)
  (setq s (strcase (vl-string-trim " \t\r\n" name)))
  (and (>= (strlen s) 5)
    (= (substr s 1 4) "ZMR_"))
)

(defun HT-MandatoryKey (name / s num)
  (setq s   (strcase (vl-string-trim " \t\r\n" name))
    num (atoi (substr s 5)))
  (list num s)
)

(defun HT-MandatoryLess (a b / ka kb)
  (setq ka (HT-MandatoryKey a)
    kb (HT-MandatoryKey b))
  (cond
    ((< (car ka) (car kb)) T)
    ((> (car ka) (car kb)) nil)
    (T (< (cadr ka) (cadr kb))))
)

;; 按 Tab 拆分字符串，保留空段
(defun HT-SplitTabs (str / pos lst tab)
  (setq tab (chr 9)
    lst '())
  (while (setq pos (vl-string-search tab str))
    (setq lst (cons (substr str 1 pos) lst))
    (setq str (substr str (+ pos 2)))
  )
  (setq lst (cons str lst))
  (reverse lst)
)

;; 从 Add_Layers.txt 读取所有有效图层行
;; 返回：((名称 颜色 线型 线宽 打印 说明) ...)
(defun HT-ReadLayerTxt (txtFile / f line lines s parts name rec lst)
  (setq lst '())
  (if (and txtFile (setq f (open txtFile "r")))
    (progn
      (while (setq line (read-line f))
        (setq line (HT-TrimBOM line))
        (setq s (vl-string-trim " \t\r\n" line))
        (if (and (/= s "") (/= (substr s 1 1) "<"))
          (progn
            (setq parts (HT-SplitTabs line))
            (setq name (vl-string-trim " \t\r\n" (car parts)))
            (if (/= name "")
              (progn
                (while (< (length parts) 6)
                  (setq parts (append parts (list "")))
                )
                (setq rec
                  (mapcar
                    '(lambda (x) (vl-string-trim " \t\r\n" x))
                    (list (nth 0 parts) (nth 1 parts) (nth 2 parts)
                      (nth 3 parts) (nth 4 parts) (nth 5 parts))
                  )
                )
                (setq lst (cons rec lst))
              )
            )
          )
        )
      )
      (close f)
    )
  )
  (reverse lst)
)

(defun HT-LayerToTxtLine (x)
  (strcat (car x) "\t" (cadr x) "\t" (caddr x) "\t"
    (cadddr x) "\t" (nth 4 x) "\t" (nth 5 x))
)

(defun HT-TxtRowName (line / s pos nm)
  (setq s (vl-string-trim " \t\r\n" (HT-TrimBOM line)))
  (if (or (= s "") (= (substr s 1 1) "<"))
    nil
    (progn
      (setq pos (vl-string-search "\t" s))
      (setq nm (if pos (substr s 1 pos) s))
      (setq nm (vl-string-trim " \t\r\n" nm))
      (if (= nm "") nil (strcase nm))
    )
  )
)

(defun HT-ExcelLocked-p (path / dir base)
  (if (and path
        (setq dir  (vl-filename-directory path)
          base (vl-filename-base path)))
    (or (findfile (strcat dir "\\~$" base ".xls"))
      (findfile (strcat dir "\\~$" base ".xlsx"))
      (findfile (strcat dir "\\~$" base ".xlsm")))
    nil
  )
)

(defun HT-GetCellStr (ws addr / rng v)
  (setq rng (vl-catch-all-apply 'vlax-get-property (list ws "Range" addr)))
  (if (or (null rng) (vl-catch-all-error-p rng))
    ""
    (progn
      (setq v (vl-catch-all-apply 'vlax-get-property (list rng 'Value)))
      (if (vl-catch-all-error-p v)
        ""
        (progn
          (setq v (vlax-variant-value v))
          (cond
            ((= (type v) 'STR)  (vl-string-trim " \t\r\n" v))
            ((= (type v) 'INT)  (itoa v))
            ((= (type v) 'REAL) (HT-Rtosr v))
            (T "")
          )
        )
      )
    )
  )
)

(defun HT-GetRowData (ws r / cols lst)
  (setq cols '("A" "B" "C" "D" "E" "F")
    lst  '())
  (foreach c cols
    (setq lst (append lst (list (HT-GetCellStr ws (strcat c (itoa r))))))
  )
  lst
)

(defun HT-InsertRows (ws row cnt / rng)
  (if (> cnt 0)
    (progn
      (setq rng (vlax-get-property ws "Range"
                  (strcat "A" (itoa row) ":A" (itoa (+ row cnt -1)))))
      (vl-catch-all-apply
        'vlax-invoke-method
        (list (vlax-get-property rng "EntireRow") "Insert"))
    )
  )
)

(defun HT-DeleteRows (ws row cnt / rng)
  (if (> cnt 0)
    (progn
      (setq rng (vlax-get-property ws "Range"
                  (strcat "A" (itoa row) ":A" (itoa (+ row cnt -1)))))
      (vl-catch-all-apply
        'vlax-invoke-method
        (list (vlax-get-property rng "EntireRow") "Delete"))
    )
  )
)

(defun HT-ClearRange (ws r1 r2 / rng)
  (if (<= r1 r2)
    (progn
      (setq rng (vlax-get-property ws "Range"
                  (strcat "A" (itoa r1) ":F" (itoa r2))))
      (vl-catch-all-apply 'vlax-invoke-method (list rng "ClearContents"))
    )
  )
)

;; ★ 新增：把 A~F 指定行范围取消加粗（保留标题行本身加粗）
(defun HT-UnboldRange (ws r1 r2 / rng fnt)
  (if (and ws r1 r2 (<= r1 r2))
    (progn
      (setq rng (vl-catch-all-apply 'vlax-get-property
                  (list ws "Range" (strcat "A" (itoa r1) ":F" (itoa r2)))))
      (if (and rng (not (vl-catch-all-error-p rng)))
        (progn
          (setq fnt (vl-catch-all-apply 'vlax-get-property (list rng "Font")))
          (if (and fnt (not (vl-catch-all-error-p fnt)))
            (vl-catch-all-apply
              'vlax-put-property (list fnt "Bold" :vlax-false))
          )
        )
      )
    )
  )
)


;; ============================================================================
;; 2. Excel操作函数
;; ============================================================================


;;-------------------------------------------------------------------------------
;;Created By:   Terry Miller (Email: terrycadd@yahoo.com)
;;              (URL: http://web2.airmail.net/terrycad)
;;
;; Thank you very much Terry Miller provide function !!
;;
;;中文注释 ModelGuru-Chen 2016-11-29
;;--------------------------------------------------------------------------------
;;已知最大数据范围的情况下用这种
;;函数示例：
;;(defun c:tt ();;取得excel文件的单元格值组成的表单，按列数从左到右组成表，然后再按行数从上到下组合成总表单。之后getcell取值
;;   (vl-load-com)
;;   (HT-GetExcel "F:/333.xls" "sheet1" "h20");;路径的目录分隔符可以用\\，参数为"文件路径" "工作表名称" "最大单元格编号"
;;   (setq b (HT-GetCell "h16"));;取H6单元格的值
;;   (princ "\n单元格H16的值为:")
;;   (princ)
;;)
;;未知范围下提取和赋值用打开后取值后关闭文件，GetExcel与GetCell联合使用
;;函数示例：
;;(defun c:tt1 ();;向excel空白文件的单元格内添加数据。
;;  (HT-OpenExcel "F:/333.xls" "Sheet1" nil);参数为"工作薄(文件)路径" "工作表名称" "可见状态"
;;  (HT-PutCell "A1" (list "GP093" 58.5 17 "Base" "3'-6 1/4\""));可循环持续加入，参数为"开始单元格" "数据/数据清单"
;;  (HT-CloseExcel "F:/333.xls");<-- Edit Filename.xls
;;  (princ)
;;)
;;--------------------------------------------------------------------------------

;;从文件中获取到指定最大单元格内的所有值,HT-GetExcel与HT-GetCell联合使用
;;用法: (HT-GetExcel "C:\\Temp\\Temp.xls" "Sheet1" "E19") = 从sheet1工作表读取到单元格 E19
;;----- (HT-GetExcel "C:\\Temp\\Temp.xls" nil "XYZ123") = 从当前工作表读取到单元格到 XYZ123
;(if (setq data (HT-GetExcel "D:\\test.xlsx" "Sheet1" nil))
;  (princ "\n读取成功")
;  (princ "\n读取失败（可能未安装 Excel 或文件问题）")
;)
;先调用HT-OpenExcel打开Excel再使用HT-GetExcel最好，HT-OpenExcel会检测和处理当前已打开的Excel并关闭所有已打开的文件
;如果不想关闭当前Excel就可以使用使用Excel
(defun HT-GetExcel (ExcelFile$ SheetName$ MaxRange$ /
                     Column# curregion Data@ ColumnRow@ ExcelRange^ ExcelValue
                     ExcelVariant^ MaxColumn# MaxRow# Range$ Row# Worksheet wb)
  ;; 1. 检查文件
  (if (/= (type ExcelFile$) 'STR)
    (progn
      (alert "未指定 Excel 文件。")
      nil
    )
    (if (not (setq ExcelFile$ (findfile ExcelFile$)))
      (progn
        (alert (strcat "Excel 文件未找到: " ExcelFile$))
        nil
      )
      (progn
        (gc)

        ;; 2. 检查是否已有 Excel 在运行
        (setq *ExcelApp% (vl-catch-all-apply 'vlax-get-object '("Excel.Application")))
        (if (and (not (vl-catch-all-error-p *ExcelApp%)) *ExcelApp%)
          (progn
            (alert "请先关闭所有已打开的 Excel，再重新执行。")
            (vlax-release-object *ExcelApp%)
            (setq *ExcelApp% nil)
            (gc)
            nil
          )
          (progn
            ;; 3. 获取或创建 Excel（没装 Excel 时会在这里失败）
            (setq *ExcelApp%
              (vl-catch-all-apply 'vlax-get-or-create-object '("Excel.Application"))
            )
            (if (or (vl-catch-all-error-p *ExcelApp%) (null *ExcelApp%))
              (progn
                (alert "无法启动 Excel，请确认已安装 Microsoft Excel。")
                (setq *ExcelApp% nil)
                nil
              )
              (progn
                ;; 4. 打开工作簿
                (setq wb
                  (vl-catch-all-apply
                    'vlax-invoke-method
                    (list (vlax-get-property *ExcelApp% 'WorkBooks) 'Open ExcelFile$)
                  )
                )
                (if (or (vl-catch-all-error-p wb) (null wb))
                  (progn
                    (alert (strcat "打开 Excel 文件失败: " ExcelFile$))
                    (vl-catch-all-apply 'vlax-invoke-method (list *ExcelApp% 'Quit))
                    (vl-catch-all-apply 'vlax-release-object (list *ExcelApp%))
                    (setq *ExcelApp% nil)
                    (gc)
                    nil
                  )
                  (progn
                    ;; 激活指定工作表
                    (if (and SheetName$ (= (type SheetName$) 'STR) (/= SheetName$ ""))
                      (vlax-for Worksheet (vlax-get-property *ExcelApp% "Sheets")
                        (if (= (vlax-get-property Worksheet "Name") SheetName$)
                          (vlax-invoke-method Worksheet "Activate")
                        )
                      )
                    )

                    ;; 确定范围
                    (if (and MaxRange$ (= (type MaxRange$) 'STR) (/= MaxRange$ ""))
                      (progn
                        (setq ColumnRow@ (HT-ColumnRow MaxRange$))
                        (setq MaxColumn# (nth 0 ColumnRow@))
                        (setq MaxRow#    (nth 1 ColumnRow@))
                      )
                      (progn
                        (setq CurRegion
                          (vlax-get-property
                            (vlax-get-property
                              (vlax-get-property *ExcelApp% "ActiveSheet") "Range" "A1")
                            "CurrentRegion")
                        )
                        (setq MaxRow#    (vlax-get-property (vlax-get-property CurRegion "Rows") "Count"))
                        (setq MaxColumn# (vlax-get-property (vlax-get-property CurRegion "Columns") "Count"))
                      )
                    )

                    ;; 读取数据
                    (setq *ExcelData@ nil)
                    (setq Row# 1)
                    (repeat MaxRow#
                      (setq Data@ nil)
                      (setq Column# 1)
                      (repeat MaxColumn#
                        (setq Range$ (strcat (HT-Number2Alpha Column#) (itoa Row#)))
                        (setq ExcelRange^ (vlax-get-property *ExcelApp% "Range" Range$))
                        (setq ExcelVariant^ (vlax-get-property ExcelRange^ 'Value))
                        (setq ExcelValue (vlax-variant-value ExcelVariant^))
                        (setq ExcelValue
                          (cond
                            ((= (type ExcelValue) 'INT)  (itoa ExcelValue))
                            ((= (type ExcelValue) 'REAL) (HT-Rtosr ExcelValue))
                            ((= (type ExcelValue) 'STR)  (vl-string-trim " " ExcelValue))
                            (T "")
                          )
                        )
                        (setq Data@ (append Data@ (list ExcelValue)))
                        (setq Column# (1+ Column#))
                      )
                      (setq *ExcelData@ (append *ExcelData@ (list Data@)))
                      (setq Row# (1+ Row#))
                    )

                    ;; 关闭并退出
                    (vl-catch-all-apply
                      'vlax-invoke-method
                      (list (vlax-get-property *ExcelApp% "ActiveWorkbook") 'Close :vlax-false)
                    )
                    (vl-catch-all-apply 'vlax-invoke-method (list *ExcelApp% 'Quit))
                    (vl-catch-all-apply 'vlax-release-object (list *ExcelApp%))
                    (setq *ExcelApp% nil)
                    (gc)

                    *ExcelData@
                  )
                )
              )
            )
          )
        )
      )
    )
  )
)


;;在HT-GetExcel之后使用，调用其留下的*ExcelData@全局数据组合列表
;;获取指定单元格内的值
;;用法: (HT-GetCell "E19") = value of cell E19
(defun HT-GetCell (Cell$ / Column# ColumnRow@ Return Row#)
  (setq ColumnRow@ (HT-ColumnRow Cell$))
  (setq Column# (1- (nth 0 ColumnRow@)))
  (setq Row# (1- (nth 1 ColumnRow@)))
  (setq Return "")
  (if *ExcelData@
    (if (and (>= (length *ExcelData@) Row#)(>= (length (nth 0 *ExcelData@)) Column#))
      (setq Return (nth Column# (nth Row# *ExcelData@)))
    );if
  );if
  Return
)

;;打开Excel软件并打开指定文件
;;用法: (HT-OpenExcel "C:\\Temp\\Temp.xls" "Sheet2" t) = 以窗口打开文件
;;----- (HT-OpenExcel "C:\\Temp\\Temp.xls" nil nil) = 以隐藏方式打开文件并跳转到默认当前工作表
;;----- (HT-OpenExcel nil "Parts List" nil) =  新建一个电子表格清单表并创建一个部分隐藏的会话
;(if (HT-OpenExcel "D:\\test.xlsx" "Sheet1" T)
;  (princ "\nExcel 已打开")
;  (princ "\nExcel 打开失败，流程中止")
;)
;; 打开 Excel：文件存在则打开；不存在则新建工作簿
;; 原则：有 Excel 就优先用 Excel；若已有 Excel 打开，先关闭所有工作簿并退出，再重新启动
;; 返回 T 成功，nil 失败（失败后由调用方退化到 TXT）
(defun HT-OpenExcel (ExcelFile$ SheetName$ Visible /
                      Sheet$ Sheets@ Worksheet wb errMsg app ro
                      wbs wbItem cnt tries closeFailed res)
  (vl-load-com)
  (gc)

  ;; ============================================================
  ;; 1. 关闭当前已打开的所有 Excel 实例/工作簿
  ;; ============================================================
  (setq tries 0
    closeFailed nil)

  (while (< tries 6)
    (setq app (vl-catch-all-apply 'vlax-get-object '("Excel.Application")))
    (if (and app (not (vl-catch-all-error-p app)))
      (progn
        ;; 禁止保存提示，避免隐藏窗口阻塞
        (vl-catch-all-apply
          'vlax-put-property (list app 'DisplayAlerts :vlax-false))

        ;; 逐个关闭工作簿（从第1个开始，避免 vlax-for 边删边遍历问题）
        (setq cnt 0)
        (while (< cnt 200)
          (setq wbs (vl-catch-all-apply
                      'vlax-get-property (list app 'Workbooks)))
          (if (or (null wbs) (vl-catch-all-error-p wbs))
            (setq cnt 200)
            (progn
              (setq wbItem (vl-catch-all-apply
                             'vlax-get-property (list wbs 'Item 1)))
              (if (or (null wbItem) (vl-catch-all-error-p wbItem))
                (setq cnt 200)
                (progn
                  (setq res (vl-catch-all-apply
                              'vlax-invoke-method
                              (list wbItem 'Close :vlax-false)))
                  (if (vl-catch-all-error-p res)
                    (setq closeFailed T
                      cnt 200)
                    (setq cnt (1+ cnt))
                  )
                )
              )
            )
          )
        )

        (if closeFailed
          (setq tries 10)
          (progn
            (setq res (vl-catch-all-apply
                        'vlax-invoke-method (list app 'Quit)))
            (if (vl-catch-all-error-p res)
              (setq closeFailed T
                tries 10)
              (progn
                (vl-catch-all-apply 'vlax-release-object (list app))
                (setq app nil)
                (gc)
                (setq tries (1+ tries))
              )
            )
          )
        )
      )
      ;; 没有检测到运行中的 Excel
      (setq tries 10)
    )
  )

  (if closeFailed
    (progn
      (princ "\n已打开的 Excel 关闭失败，跳过 Excel。")
      (setq *ExcelApp% nil)
      nil
    )
    ;; ============================================================
    ;; 2. 启动新的 Excel 实例
    ;; ============================================================
    (progn
      (setq *ExcelApp%
        (vl-catch-all-apply
          'vlax-get-or-create-object '("Excel.Application")))
      (if (or (vl-catch-all-error-p *ExcelApp%) (null *ExcelApp%))
        (progn
          (princ "\n无法启动 Excel。")
          (setq *ExcelApp% nil)
          nil
        )
        (progn
          ;; 关键设置：后台、禁弹窗、跳过文件验证、禁宏
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'Visible :vlax-false))
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'DisplayAlerts :vlax-false))
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'EnableEvents :vlax-false))
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'AskToUpdateLinks :vlax-false))
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'ScreenUpdating :vlax-false))
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'AutomationSecurity 3))
          (vl-catch-all-apply 'vlax-put-property (list *ExcelApp% 'FileValidation 1))

          (setq *ExcelFile$
            (if (and (= (type ExcelFile$) 'STR)
                  (/= (vl-string-trim " \t\r\n" ExcelFile$) ""))
              (if (findfile ExcelFile$)
                (findfile ExcelFile$)
                ""
              )
              ""
            )
          )

          ;; 存在则 Open，不存在则 Add
          (if (/= *ExcelFile$ "")
            (setq wb
              (vl-catch-all-apply
                'vlax-invoke-method
                (list (vlax-get-property *ExcelApp% 'WorkBooks)
                  'Open *ExcelFile$)))
            (setq wb
              (vl-catch-all-apply
                'vlax-invoke-method
                (list (vlax-get-property *ExcelApp% 'WorkBooks) 'Add)))
          )

          (if (or (vl-catch-all-error-p wb) (null wb))
            (progn
              (setq errMsg
                (if (vl-catch-all-error-p wb)
                  (vl-catch-all-error-message wb)
                  "Workbooks.Open/Add 返回 nil"))
              (princ (strcat "\n打开/新建 Excel 失败: " errMsg))
              (vl-catch-all-apply 'vlax-invoke-method (list *ExcelApp% 'Quit))
              (vl-catch-all-apply 'vlax-release-object (list *ExcelApp%))
              (setq *ExcelApp% nil)
              (gc)
              nil
            )
            (progn
              ;; 只读文件不继续改
              (setq ro (vl-catch-all-apply 'vlax-get-property (list wb 'ReadOnly)))
              (if (and (not (vl-catch-all-error-p ro)) (= ro :vlax-true))
                (progn
                  (princ "\nExcel 文件为只读，跳过 Excel。")
                  (vl-catch-all-apply 'vlax-invoke-method (list wb 'Close :vlax-false))
                  (vl-catch-all-apply 'vlax-invoke-method (list *ExcelApp% 'Quit))
                  (vl-catch-all-apply 'vlax-release-object (list *ExcelApp%))
                  (setq *ExcelApp% nil)
                  (gc)
                  nil
                )
                (progn
                  (if Visible
                    (vl-catch-all-apply 'vla-put-visible (list *ExcelApp% :vlax-true)))

                  ;; 激活/新建工作表
                  (if (and (= (type SheetName$) 'STR) (/= SheetName$ ""))
                    (progn
                      (setq Sheets@ nil)
                      (vlax-for Sheet$ (vlax-get-property *ExcelApp% "Sheets")
                        (setq Sheets@
                          (append Sheets@
                            (list (vlax-get-property Sheet$ "Name")))))
                      (if (member SheetName$ Sheets@)
                        (vlax-for Worksheet (vlax-get-property *ExcelApp% "Sheets")
                          (if (= (vlax-get-property Worksheet "Name") SheetName$)
                            (vlax-invoke-method Worksheet "Activate")))
                        (progn
                          (setq Worksheet
                            (vlax-invoke-method
                              (vlax-get-property *ExcelApp% "Sheets") "Add"))
                          (vl-catch-all-apply
                            'vlax-put-property
                            (list Worksheet "Name" SheetName$))
                          (vl-catch-all-apply
                            'vlax-invoke-method
                            (list Worksheet "Activate")))))
                  )
                  T
                )
              )
            )
          )
        )
      )
    )
  )
)


;;返回当前已激活工作表的已使用范围(无参数)
;;用法: (HT-GetExistingdatarange)
;;返回值:("A1" "F41"),("B2" "G51")
(defun HT-GetExistingdatarange (/ activesheet% cellend cellstart columnsum endcolumn endrow return rowsum startcolumn startrow usedrange%)
  (setq return '())
  (setq activesheet% (vlax-get-property *ExcelApp% 'ActiveSheet)) ;取当前工作表的VLA对象名
  (setq usedrange% (vlax-get-property activesheet% 'UsedRange)) ;;取当前工作表的使用范围
  (setq startcolumn (vlax-get-property usedrange% 'Column)) ;;返回起始列
  (setq startrow (vlax-get-property usedrange% 'Row));;返回起始行
  (setq columnsum (vlax-get-property (vlax-get-property usedrange% 'Columns) 'Count)) ;;返回有数据的总列数
  (setq rowsum (vlax-get-property (vlax-get-property usedrange% 'Rows) 'Count));;返回有数据的总行数
  ;;数字合计
  (setq endcolumn (1- (+ startcolumn columnsum)))
  (setq endrow (1- (+ startrow rowsum)))
  ;;转视窗专用字符串
  (setq cellstart (strcat (HT-Number2Alpha startcolumn) (itoa startrow)))
  (setq cellend (strcat (HT-Number2Alpha endcolumn) (itoa endrow)))
  (setq return (list cellstart cellend))
  return
)

;;为指定单元格赋值
;;用法: (HT-PutCell "A1" "PART NUMBER") = 在A1单元格存入字符串
;;----- (HT-PutCell "B3" '("Dim" 7.5 "9.75")) = 从B3单元格开始赋值
(defun HT-PutCell (StartCell$ Data@ / Cell$ Column# ExcelRange Row#)
  (if (= (type Data@) 'STR)
    (setq Data@ (list Data@))
  )
  (setq ExcelRange (vlax-get-property *ExcelApp% "Cells"))
  (if (HT-Cell-p StartCell$)
    (setq Column# (car (HT-ColumnRow StartCell$))
      Row# (cadr (HT-ColumnRow StartCell$))
    );setq
    (if (vl-catch-all-error-p
          (setq Cell$ (vl-catch-all-apply 'vlax-get-property
                        (list (vlax-get-property *ExcelApp% "ActiveSheet") "Range" StartCell$))
          );setq
        );vl-catch-all-error-p
      (alert (strcat "The cell ID \"" StartCell$ "\" is invalid."))
      (setq Column# (vlax-get-property Cell$ "Column")
        Row# (vlax-get-property Cell$ "Row")
      );setq
    );if
  );if
  (if (and Column# Row#)
    (foreach Item Data@
      (vlax-put-property ExcelRange "Item" Row# Column# (vl-princ-to-string Item))
      (setq Column# (1+ Column#))
    );foreach
  );if
  (princ)
)

;;关闭Excel软件
;;用法: (HT-CloseExcel "C:\\Temp\\Temp.xls") = 保存并关闭
;;----- (HT-CloseExcel nil) = 不保存关闭
(defun HT-CloseExcel (ExcelFile$ / Saveas ext fmt wb)
  (setq Saveas nil)
  (if *ExcelApp%
    (progn
      (setq wb
        (vl-catch-all-apply
          'vlax-get-property (list *ExcelApp% "ActiveWorkbook")))

      (if (and ExcelFile$
            wb
            (not (vl-catch-all-error-p wb)))
        (progn
          (if (and *ExcelFile$ (/= *ExcelFile$ "")
                (= (strcase ExcelFile$) (strcase *ExcelFile$)))
            (if (findfile ExcelFile$)
              (vl-catch-all-apply
                'vlax-invoke-method (list wb "Save"))
              (setq Saveas T)
            )
            (setq Saveas T)
          )

          (if Saveas
            (progn
              (setq ext (strcase (vl-filename-extension ExcelFile$)))
              (setq fmt (cond
                          ((= ext ".XLS")  56)
                          ((= ext ".XLSX") 51)
                          ((= ext ".XLSM") 52)
                          (T -4143)))
              (vl-catch-all-apply
                'vlax-invoke-method
                (list wb "SaveAs" ExcelFile$ fmt "" "" :vlax-false :vlax-false nil))
            )
          )
        )
      )

      (if (and wb (not (vl-catch-all-error-p wb)))
        (vl-catch-all-apply
          'vlax-invoke-method (list wb 'Close :vlax-false))
      )

      (vl-catch-all-apply
        'vlax-invoke-method (list *ExcelApp% 'Quit))
      (vl-catch-all-apply
        'vlax-release-object (list *ExcelApp%))
    )
  )
  (setq *ExcelApp% nil *ExcelFile$ nil)
  (gc)
  (princ)
)

;;返回单元格编号转-->行号与列号后的数字列表
;;用法: (HT-ColumnRow "ABC987") = '(731 987)
(defun HT-ColumnRow (Cell$ / Column$ Char$ Row#)
  (setq Column$ "")
  (while (< 64 (ascii (setq Char$ (strcase (substr Cell$ 1 1)))) 91)
    (setq Column$ (strcat Column$ Char$)
      Cell$ (substr Cell$ 2)
    );setq
  );while
  (if (and (/= Column$ "") (numberp (setq Row# (read Cell$))))
    (list (HT-Alpha2Number Column$) Row#)
    '(1 1);如果有问题就默认为A1单元格
  );if
)

;;EXCLE列专用英文字符串转数字
;;用法: (HT-Alpha2Number "ABC") = 731
(defun HT-Alpha2Number (Str$ / Num#)
  (if (= 0 (setq Num# (strlen Str$)))
    0
    (+ (* (- (ascii (strcase (substr Str$ 1 1))) 64) (expt 26 (1- Num#)))
      (HT-Alpha2Number (substr Str$ 2))
    );+
  );if
)

;;数字转EXCLE列专用英文字符串
;;用法: (HT-Number2Alpha 731) = "ABC"
(defun HT-Number2Alpha (Num# / Val#)
  (if (< Num# 27)
    (chr (+ 64 Num#))
    (if (= 0 (setq Val# (rem Num# 26)))
      (strcat (HT-Number2Alpha (1- (/ Num# 26))) "Z")
      (strcat (HT-Number2Alpha (/ Num# 26)) (chr (+ 64 Val#)))
    );if
  );if
)

;;检测单元格编号格式是否正确
;;用法: (HT-Cell-p "B12") = t, (HT-Cell-p "BT") = nil
(defun HT-Cell-p (Cell$)
  (and (= (type Cell$) 'STR)
    (or (= (strcase Cell$) "A1")
      (not (equal (HT-ColumnRow Cell$) '(1 1)))
    );or
  );and
)

;;返回指定单元格的以上或以下第 N 行的单元格编号
;;用法: (HT-Row+n "B12" 3) = "B15", (HT-Row+n "B12" -3) = "B9"
(defun HT-Row+n (Cell$ Num#)
  (setq Cell$ (HT-ColumnRow Cell$))
  (strcat (HT-Number2Alpha (car Cell$)) (itoa (max 1 (+ (cadr Cell$) Num#))))
)

;;返回指定单元格的以左或以右第 N 列的单元格编号
;;用法: (HT-Column+n "B12" 3) = "E12", (HT-Column+n "B12" -1) = "A12"
(defun HT-Column+n (Cell$ Num#)
  (setq Cell$ (HT-ColumnRow Cell$))
  (strcat (HT-Number2Alpha (max 1 (+ (car Cell$) Num#))) (itoa (cadr Cell$)))
)

;;用于将一个实数转成短实数字符串并去掉拖尾
(defun HT-Rtosr (RealNum~ / DimZin# ShortReal$)
  (setq DimZin# (getvar "DIMZIN"))
  (setvar "DIMZIN" 8)
  (setq ShortReal$ (rtos RealNum~ 2 8))
  (setvar "DIMZIN" DimZin#)
  ShortReal$
)