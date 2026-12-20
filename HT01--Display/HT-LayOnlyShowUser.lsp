;只显用户画图专用图层
(defun HT-LayOnlyShowUser (/ clayer i lay lay_lst htg_layerList_user raw
                             userNames userUpper parsed name item)
  (vl-load-com)
  (setvar "cmdecho" 0)
  (command "_.undo" "be")
  (princ "\n--只显示用户图层")

  (setq clayer  (getvar "clayer"))
  (setq lay_lst (HT-Get-LayerList "layer"))
  (if (null lay_lst) (setq lay_lst '()))

  ;; 读取并解析 laylst_user
  (setq raw       (HT-Regedit-ReadVar "laylst_user")
        userNames '())

  (if (and raw (= (type raw) 'STR))
    (progn
      (setq raw (vl-string-trim " \t\r\n" raw))
      (if (and (/= raw "") (/= (strcase raw) "NIL"))
        (progn
          (setq parsed (vl-catch-all-apply 'read (list raw)))
          (if (and parsed
                (not (vl-catch-all-error-p parsed))
                (listp parsed))
            (progn
              (foreach item parsed
                (cond
                  ((= (type item) 'STR)
                   (setq name item))
                  ((and (listp item) (= (type (car item)) 'STR))
                   (setq name (car item)))
                  (T
                   (setq name nil))
                )
                (if (and name (= (type name) 'STR) (/= (vl-string-trim " \t\r\n" name) ""))
                  (setq userNames
                    (cons (vl-string-trim " \t\r\n" name) userNames))
                )
              )
            )
          )
        )
      )
    )
  )

  (if userNames
    ;; 有用户图层列表：关闭不在列表中的图层
    (progn
      (setq userUpper (mapcar 'strcase userNames))
      (setq lay_lst
        (vl-remove-if
          '(lambda (x) (member (strcase x) userUpper))
          lay_lst
        )
      )
      (princ "\n已读取用户图层列表。")
    )
    ;; 列表为 nil 或无效：关闭除当前图层外的所有图层
    (progn
      (setq lay_lst
        (vl-remove-if
          '(lambda (x) (= (strcase x) (strcase clayer)))
          lay_lst
        )
      )
      (princ "\n未设置用户图层，将关闭除当前图层外的所有图层。")
    )
  )

  ;; 逐个关闭；当前图层始终跳过
  (setq i 0)
  (while (< i (length lay_lst))
    (setq lay (nth i lay_lst))
    (if (/= (strcase lay) (strcase clayer))
      (command "_.layer" "off" lay "")
    )
    (setq i (1+ i))
  )

  (princ "\n非用户图层均已关闭。")
  (command "_.undo" "e")
  (setvar "cmdecho" 1)
  (princ)
)
