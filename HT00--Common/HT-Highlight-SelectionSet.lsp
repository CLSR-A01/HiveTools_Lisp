;;功能：亮显图元名列表(在当前文档中创建选择再亮显)
;;参数：ename_lst 图元名列表或nil
;;参数：doc VLA文档对象（不能为nil）
(defun HT-Highlight-EnameList (ename_lst doc / a flag newSset ssets)
  (if ename_lst
    (progn
      (setq newSset (HT-List->SS ename_lst))   ; ← 改名
      (sssetfirst nil newSset)                 ; ← 同步
      (setq
        ssets (vla-get-SelectionSets doc)
        a     0
      )
      (repeat (vla-get-count ssets)
        (if (= (vla-get-name (vla-item ssets a)) "NEW_SET")
          (progn
            (setq flag T)
            (setq newSset (vla-Item ssets a))
          )
        )
        (setq a (1+ a))
      )
      (if (null flag)
        (setq newSset (vla-add ssets "NEW_SET"))
      )
      (vla-selectOnScreen newSset)
    )
  )
) ;defun_end


;;功能：亮显当前文档中指定的选择集
;;参数：ss 选择集名称或nil
;;参数：doc VLA文档对象（不能为nil）
(defun HT-Highlight-SelectionSet (ss doc / a flag newsset ssets)
  (if ss
    (progn
      (sssetfirst nil ss)
      (setq
        ssets (vla-get-SelectionSets doc)
        a     0
      )
      (repeat (vla-get-count ssets)
        (if (= (vla-get-name (vla-item ssets a)) "NEW_SET")
          (progn
            (setq flag T)
            (setq newsset (vla-Item ssets a))
          )
        )
        (setq a (1+ a))
      )
      (if (null flag)
        (setq newSset (vla-add ssets "NEW_SET"))
      )
      (vla-selectOnScreen newSset)
    )
  )
);defun_end