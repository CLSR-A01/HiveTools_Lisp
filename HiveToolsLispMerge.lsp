;;lsp文本合并程序
(defun c:HiveToolsLispMerge (/ path)
  (setvar "cmdecho" 0)
  (print "HiveTools_Lisp 编译用源码合并\n")
  (setq path "G:\\02--SDK及相关资料\\008--AutoLisp插件\\3--1--HiveTools_Lisp_V1.0_Src");;根据项目所在及时调整
  (HiveTools_Lisp_Merge_Main path)
  (print "源码合并已完成，请前往相关目录检验\n")
  (setvar "cmdecho" 1)
  (princ)
)


(defun HiveTools_Lisp_Merge_Main (path / dir_lst file_new file2 fileName file_lst path_new
                              file_path subdir txt txt_str ext)
  (setq dir_lst (cdr (cdr (vl-directory-files path))))
  ;; dir_lst 值
  ;; ("HT00--Common" "HT01--Display" "HT02--Select" "HT03--Create" "HT04--Modify"
  ;;  "HT05--Other"  "HT06--System"  "HT07--Command" "HT08--Load")
  
  (foreach i dir_lst
    (if (and
          (vl-file-directory-p (strcat path "\\" i))        ;; 判断是否为目录
          (not (member (strcase i) '("COMPILE" "RELEASE"))) ;; 排除 Compile 和 Release（不区分大小写）
        )
      (progn
        (setq fileName (strcat i ".lsp"))
        (setq path_new (strcat path "\\Compile\\" fileName)) ;; 前导路径 + Compile + 目录名.lsp
        (setq file_new (open path_new "w"))
        
        (setq file_lst
          (cdr (cdr (vl-directory-files
                      (setq subdir (strcat path "\\" i))))))
        
        (foreach n file_lst
          (setq file_path (strcat subdir "\\" n))
          
          ;; ★ 只处理非目录、且扩展名为 .lsp 的文件（不区分大小写）
          (if (and
                (not (vl-file-directory-p file_path))
                (setq ext (vl-filename-extension file_path))
                (= (strcase ext) ".LSP")
              )
            (progn
              (setq file2 (open file_path "r"))
              (if file2
                (progn
                  (setq txt nil)
                  (while (setq txt_str (read-line file2))
                    (setq txt (append txt (list txt_str)))
                  )
                  (close file2)
                  
                  (foreach str txt
                    (write-line str file_new)
                  )
                  (write-line "" file_new)
                  (write-line ";;******************************" file_new)
                )
              )
            )
          )
        )
        (close file_new)
      )
    )
  )
) ;defun_end


(defun c:HiveToolsLispGetFileName (/ path)
  (setvar "cmdecho" 0)
  (print "HiveTools_Lisp 子文件夹下的文件名称汇总\n")
  (setq path "G:\\02--SDK及相关资料\\008--AutoLisp插件\\3--1--HiveTools_Lisp_V1.0_Src");;根据项目所在及时调整
  (HiveTools_Lisp_Merge_FileName path)
  (print "文件名称提取已完成！")
  (setvar "cmdecho" 1)
  (princ)
)


(defun HiveTools_Lisp_Merge_FileName (path / dir_lst file_new file2 fileName file_lst path_new file_path subdir txt txt_str)
  (setq dir_lst (cdr (cdr (vl-directory-files path))))
  ;; dir_lst 值
  ;;("HT00--Common" "HT01--Display" "HT02--Select"  "HT03--Create" "HT04--Modify"
  ;; "HT05--Other"  "HT06--System"  "HT07--Command" "HT08--Load")
  (foreach i dir_lst
    (if (vl-file-directory-p (strcat path "\\" i));;判断是否为目录
      (progn
        (setq fileName (strcat i "_FileName" ".txt"))
        (setq path_new (strcat path "\\" fileName));;前导路径path+中间目录Compile+当前目录fileName+扩展名lsp组成新路径
        (setq file_new (open path_new "w"))
        (setq file_lst (cdr (cdr (vl-directory-files (setq subdir (strcat path "\\" i))))))
        (foreach n file_lst
          (setq file_path (strcat subdir "\\" n))
          (if (vl-filename-extension file_path);;如果是带扩展名的文件则读取其内容，若要限制为lsp文件可在此判断
            (write-line (strcat "\"" (vl-filename-base n) "\"") file_new)
          ) ;if
        );foreach
        (close file_new)
      );progn
    );if
  );foreach
);defun_end
