;;功  能：返回选择集按 Y 方向升序排列的图元名列表
(defun HT-Sort->SS-Y (ss / en en+pt_lst i pt_y)
  (setq i 0
    en+pt_lst nil
  )
  (repeat (sslength ss)
    (setq en (ssname ss i))
    (setq pt_y (cadr (HT-Get-9pt-Ent en 1)))
    (setq en+pt_lst (cons (list en pt_y) en+pt_lst))
    (setq i (1+ i))
  ) ;repeat
  (setq en+pt_lst (vl-sort en+pt_lst (function (lambda (a b) (< (cadr a)(cadr b))))))
  (mapcar 'car en+pt_lst)
);defun
