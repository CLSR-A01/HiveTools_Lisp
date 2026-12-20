;; ============================================================================
;; HT-QT-LayMake
;; 从注册表 laylst_info 读取完整图层信息，在当前文档中创建图层。
;; 已存在的图层跳过。
;; ============================================================================
(defun HT-QT-LayMake (/ raw allInfo item nm lsta layc laylt laylw layp des
                        lays& layobj laylt& lt getlts@ countCreated
                        htg_doc)
  (vl-load-com)
  (setvar "CMDECHO" 0)
  (setq htg_doc (vla-get-activedocument (vlax-get-acad-object)))
  (vla-startundomark htg_doc)
  (princ "\n--从注册表 laylst_info 提取完整图层信息，建立图层!")

  ;; 加载常用线型
  (setq laylt& (vla-get-Linetypes htg_doc))
  (setq getlts@ '())
  (vlax-for lt laylt&
    (setq getlts@ (cons (strcase (vla-get-Name lt)) getlts@))
  )
  (if (not (member "JIS_02_2.0" getlts@))
    (vl-catch-all-apply
      'vla-Load (list laylt& "JIS_02_2.0" "acadiso.lin"))
  )

  ;; 读取 laylst_info
  (setq raw (vl-catch-all-apply 'HT-Regedit-ReadVar (list "laylst_info")))
  (if (and raw (not (vl-catch-all-error-p raw)))
    (progn
      (if (= (type raw) 'STR)
        (progn
          (setq raw (vl-string-trim " \t\r\n" raw))
          (if (or (= raw "") (= (strcase raw) "NIL"))
            (setq raw nil)
            (setq raw (vl-catch-all-apply 'read (list raw)))
          )
        )
      )
      (if (or (null raw)
            (vl-catch-all-error-p raw)
            (not (listp raw))
            (= raw '()))
        (setq allInfo nil)
        (setq allInfo raw)
      )
    )
    (setq allInfo nil)
  )

  (if (null allInfo)
    (progn
      (princ "\n未在注册表中找到有效的图层完整信息(laylst_info为空或无效)")
      (princ "\n请先执行\"备份CAD图层<HT-QT-LayBackup>\"命令备份当前CAD中的图层信息")
      (princ "\n更新注册表后再执行 HT-QT-LayMake")
    )
    (progn
      (setq lays& (vla-get-Layers htg_doc))
      (setq countCreated 0)

      (foreach item allInfo
        ;; 每个元素应为 (名称 颜色 线型 线宽 打印 说明)
        (if (and (listp item) (car item) (= (type (car item)) 'STR))
          (progn
            (setq lsta (vl-string-trim " \t\r\n" (car item)))
            (if (and (/= lsta "") (/= (substr lsta 1 1) "<"))
              (progn
                ;; 已存在则跳过
                (setq layobj
                  (vl-catch-all-apply 'vla-item (list lays& lsta)))
                (if (vl-catch-all-error-p layobj)
                  (progn
                    (setq layobj
                      (vl-catch-all-apply 'vla-Add (list lays& lsta)))
                    (if (and layobj (not (vl-catch-all-error-p layobj)))
                      (progn
                        (setq countCreated (1+ countCreated))

                        ;; 颜色
                        (setq layc (cadr item))
                        (if (and layc (= (type layc) 'STR) (/= layc ""))
                          (vl-catch-all-apply
                            'vla-put-Color (list layobj (atoi layc)))
                          (vl-catch-all-apply
                            'vla-put-Color (list layobj 7))
                        )

                        ;; 线型
                        (setq laylt (caddr item))
                        (if (and laylt (= (type laylt) 'STR) (/= laylt ""))
                          (progn
                            (if (and (/= (strcase laylt) "CONTINUOUS")
                                     (/= (strcase laylt) "BYLAYER")
                                     (not (member (strcase laylt) getlts@)))
                              (vl-catch-all-apply
                                'vla-Load (list laylt& laylt "acadiso.lin"))
                            )
                            (vl-catch-all-apply
                              'vla-put-Linetype (list layobj laylt))
                          )
                          (vl-catch-all-apply
                            'vla-put-Linetype (list layobj "Continuous"))
                        )

                        ;; 线宽
                        (setq laylw (nth 3 item))
                        (if (and laylw (= (type laylw) 'STR) (/= laylw ""))
                          (vl-catch-all-apply
                            'vla-put-Lineweight (list layobj (atoi laylw)))
                          (vl-catch-all-apply
                            'vla-put-Lineweight (list layobj -3))
                        )

                        ;; 打印状态
                        (setq layp (nth 4 item))
                        (if (and layp
                                 (= "N"
                                    (strcase
                                      (vl-string-trim " \t\r\n"
                                        (vl-princ-to-string layp)))))
                          (vl-catch-all-apply
                            'vla-put-Plottable (list layobj :vlax-false))
                          (vl-catch-all-apply
                            'vla-put-Plottable (list layobj :vlax-true))
                        )

                        ;; 说明
                        (setq des (nth 5 item))
                        (if (and des (= (type des) 'STR) (/= des ""))
                          (vl-catch-all-apply
                            'vla-put-Description (list layobj des))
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

      (if (> countCreated 0)
        (princ (strcat "\n--图层已创建成功，共新建 " (itoa countCreated) " 个图层！"))
        (princ "\n--列表中的图层均已存在，已全部跳过！")
      )
    )
  )

  (vla-endundomark htg_doc)
  (setvar "CMDECHO" 1)
  (princ)
)