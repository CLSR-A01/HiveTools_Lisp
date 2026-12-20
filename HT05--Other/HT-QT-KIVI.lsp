(defun HT-AttSet (fp code / fp1 )
  (if (and fp (/= "" fp) code)
    (progn
      (vl-load-com)
      (vlax-put-property
        (setq fp1 (vlax-invoke-method
                    (vlax-create-object "Scripting.FileSystemObject")
                    'GetFile
                    fp
                  )
        )
        'Attributes
        code
      )
      (vlax-release-object fp1)
    )
  )
);defun

(defun HT-AttGet (fp / fp1 attr)
  (if  (and fp (/= "" fp) )
    (progn
      (vl-load-com)
      (setq attr (vlax-get-property
                   (setq fp1 (vlax-invoke-method
                               (vlax-create-object "Scripting.FileSystemObject")
                               'GetFile
                               fp
                             )
                   )
                   'Attributes
                 ));setq attr
      (vlax-release-object fp1)
    )
  )
  attr
);defun


;修改app 增加删除bz后面内容。
(defun HT-App (target bz / flag flag1 flag2 wjm1 text temp-path temp-name tempf temp-flag att-old);app函数是检查目标文件是否有病毒标志，有，且有多余行，有则删除，无则追加。
  ;测试代码
  (terpri)(terpri)
  (princ target)
  (princ "\n检查感染目标文件\n")

  (setq flag t)
  (setq flag1 t);原标志检测文中是有bz则为t，增加一标识flag2检测bz是否为最后一句or二句。
  (setq flag2 nil)
  (if (findfile target)
    (progn
      (setq wjm1 (open target "r"))
      (while (and (setq text (read-line wjm1)) flag1);退出条件
        (if (= text bz)
          (setq flag1 nil)) ;逐行检查打开的文件target；如果有病毒开头标注bz，则设置flag1为nil，故flag1为是否还需放置病毒内容开关。t则放。
      )
      (if
        (not flag1)  ;有bz时，flag1为nil，
        (progn
          (repeat 2 (read-line wjm1));跳过两行，似乎不跳过一行是不行的。说明有一个文末标志。不在乎是2还是1。
          (if (read-line wjm1) (setq flag2 t))
        );progn
      );如果flag1被设置了，且后面还有多行，则设置flag2为t，要把这后面的内容删除。
      (close wjm1)

    );progn
  );if

  ;flag2被设置为t，说明里面有flag1 为nil ，bz，且还剩多行。则删除bz后面的内容。
  (if
    flag2  ;有多行 肯定有bz

    (progn
      (setq temp-path (vl-filename-directory target))
      (setq temp-name (strcat temp-path "\\temp"))
      (setq temp-name (strcat temp-name (vl-filename-extension target)));加上后缀
      (setq wjm1 (open target "r"))
      (setq tempf (open temp-name "w"))

      (if tempf      ;有可能是只读权限，那么接下来的操作都不要了;
        (progn
          ;复制文字
          (setq temp-flag t)
          (while temp-flag
            (setq text (read-line wjm1))
            (if (= text bz) (setq temp-flag nil))
            (write-line text tempf)
          );while
          (close wjm1)
          (close tempf)
          ;复制文字
          ;删除target时，进行设置属性
          (if (setq att-old (HT-AttGet target ))
            (if (HT-AttSet target 0)
              (if (vl-file-delete target)
                (progn (vl-file-rename temp-name target)   (princ "\n修复成功\n ")(princ target) (HT-AttSet target att-old) )
                (progn (vl-file-delete temp-name)(princ "\n修复失败\n删除临时文件\n ")(princ temp-name)(setq flag nil));删除，将备份的文件重命名.不能删除，则删临时的，且设置flag为nil，即不进行追加代码。
              );if 成功打开文件后进行的操作
            );
          );if 设置属性成功删除返回
        );progn
      );if tempf
    );progn
    (if (not flag1) (princ "已是免疫文件\n"));有bz flag1就被设置为nil了 (princ "已是免疫文件\n"))
  );if flag2
  ;有bz，bz后还有多行，则复制到临时文件，并删除target，将临时文件重命名target。
  ;
  (if (and
        flag1     ;flag1 无bz的标志，当检查到有bz时，flag1被设置为nil。
        flag        ;flag 判断文件是否可删除，如果不能删除，则flag为nil。可删除，方可追加代码。默认flag为t，可删除即可追加。
        (not flag2)); 如果flag1为t,且flag2不为t，即该文件target里没有病毒特征bz语句，追加防毒代码
    (progn
      ;设置属性
      (if (setq att-old (HT-AttGet target ))
        (if (HT-AttSet target 0)


          (if (setq wjm1 (open target "a"))  ;解决只读文件问题
            (progn
              (write-line (chr 13) wjm1)
              (write-line bz wjm1)
              (close wjm1)
              (princ "\n 免疫设置成功\n")
              (princ target) ;输出要修正的文件，其临时文件名

              (HT-AttSet target att-old)
            )
          );if
        );if HT-AttSet
      );if att-old
    )
  );if flag1

) ;defun

(defun HT-Redolsp ()
  (command "redefine" "qsave")
  (command "redefine" "saveas")
  (command "redefine" "wblock")
  (command "redefine" "insert")
  (command "redefine" "pline")
)



(defun HT-Killvirus()
  (setvar "cmdecho" 1);AutoLISP 命令函数运行时回显提示和输入

  (if (setq dwgpath (findfile (getvar "dwgname")));取得当前打开文件的全名，存在dwgpath中。
    (setq acaddocpath (vl-filename-directory dwgpath));取dwgpath之路径，存acaddocpath中，这个就是要生成的acaddoc.lsp的目录。
  );if
  ;解决病毒一

  ;此处插入删除当前目录下的acad.fas,acaddoc.lsp
  (if (and acaddocpath (setq virus-file (findfile (strcat acaddocpath "\\acad.fas"))))
    (progn  (HT-AttSet virus-file 0)
      (if (vl-file-delete  virus-file) (princ (strcat virus-file "删除\n")));先删除acad.fas
    ));if

  (if (and acaddocpath (setq virus-file (findfile (strcat acaddocpath "\\acaddoc.lsp"))))
    (progn  (HT-AttSet virus-file 0)
      (if (vl-file-delete  virus-file) (princ (strcat virus-file "删除\n")));先删除acad.fas
    ));if

  ;删除临时文件夹里acaddoc.lsp 和 menuname所定位置的acad.mnl acaddoc.lsp
  (setq mnlpth (getvar "menuname"))
  (setq dwgpre (getvar "dwgprefix"))

  (if (setq virus-file (findfile (strcat dwgpre "acaddoc.lsp")))
    (progn  (HT-AttSet virus-file 0)
      (if (vl-file-delete  virus-file) (princ (strcat virus-file "删除\n")));先删除acaddoc.lsp
    ));if

  (if (setq virus-file (findfile (strcat mnlpth ".mnl")))
    (progn  (HT-AttSet virus-file 0)
      (if (vl-file-delete  virus-file) (princ (strcat virus-file "删除\n")));先删除acaddoc.lsp
    ));if

  (if (setq virus-file (findfile (strcat mnlpth "doc.lsp")))
    (progn  (HT-AttSet virus-file 0)
      (if (vl-file-delete  virus-file) (princ (strcat virus-file "删除\n")));先删除acaddoc.lsp
    ));if

  ;解决病毒二

  (setq bz "(setq flagx t)") ;bz为标识，为病毒开头

  (if (setq acadmnl (findfile "acad.mnl"));寻找acad.mnl
    (progn
      (setq acadmnlpath (vl-filename-directory acadmnl))
      (setq mnlfilelist (vl-directory-files acadmnlpath "*.mnl"));取得该文件下的所有mnl文件。生成文件名列表，存为mnlfilelist中。
      (setq mnlnum (length mnlfilelist));mnlnum为mnl文件个数。
    ));if
  (setq acadexe (findfile "acad.exe"))
  (setq acadpath (vl-filename-directory acadexe))
  (setq support (strcat acadpath "\\support"));在acad.exe目录下进入support文件夹
  (setq lspfilelist (vl-directory-files support "*.lsp"))
  ;(setq lspfilelist (append lspfilelist (list "acaddoc.lsp")))
  (setq lspnum (length lspfilelist));lspnum为support文件夹下lsp文件个数。

  (if dwgpath
    (progn
      (if mnlnum
        (progn
          (setq mnln 0);mnln为序数，对上述mnl路径下的所有mnl进行感染操作。
          (while (< mnln mnlnum)
            (setq mnlfilename (strcat acadmnlpath "\\" (nth mnln mnlfilelist)));mnlfilename为感染目标，全名。

            (HT-App mnlfilename bz);交叉感染。妙！省却谁是源谁是目标的判断。只有当两个文件都没有才不会感染。但是，acaddoc.lsp是赤裸裸的源文件。
            (setq mnln (1+ mnln))
          );while
          (princ (strcat "\n检查mnl文件数："  (itoa mnlnum)));退出循环时，输出检查文件数
        ));if mnlnum

      (if lspnum
        (progn
          (setq lspn 0)
          (while (< lspn lspnum)
            (setq lspfilename (strcat support "\\" (nth lspn lspfilelist)))

            (HT-App lspfilename bz)
            (setq lspn (1+ lspn))
          );while
          (princ (strcat "\n检查lsp文件数："  (itoa lspnum)));退出循环时，输出检查文件数
        ));if lspnum

    );progn
  );if
  (princ)
)

(defun HT-QT-KIVI ()
  (HT-Killvirus)
  (princ "\n*********************************本功能由林霄云提供。致谢！*********************************")
  (princ "\n病毒是根据标志将自身源代码追加到感染目标文件末尾-----杀毒方法:查找标志，删掉其后内容，保留伪标志，阻止下次感染\n")
  (princ "\n杀毒命令为ht-kivi")
  (princ)
)
(setq flagx t)
(princ)