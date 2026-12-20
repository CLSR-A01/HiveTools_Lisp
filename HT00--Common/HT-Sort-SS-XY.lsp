;;功  能：返回选择集按 XY 方向升序排列的图元名列表
(defun HT-Sort->SS-XY (ss / en en+pt_lst i pt)
  (setq i 0
    en+pt_lst nil
  )
  (repeat (sslength ss)
    (setq en (ssname ss i))
    (setq pt (HT-Get-9pt-Ent en 1))
    (setq en+pt_lst (cons (list en pt) en+pt_lst))
    (setq i (1+ i))
  ) ;repeat
  (setq en+pt_lst (vl-sort en+pt_lst
                    (function (lambda (a b)
                                (if (= (cadadr a)(cadadr b))
                                  (< (caadr a)(caadr b))
                                  (< (cadadr a)(cadadr b))
                                )
                              )
                    )
                  )
  )
  (mapcar 'car en+pt_lst)
);defun
