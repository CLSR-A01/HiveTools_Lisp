;;功  能：返回选择集按 X 方向升序排列的图元名列表
(defun HT-Sort->SS-X (ss / en en+pt_lst i pt_x)
  (setq i 0
    en+pt_lst nil
  )
  (repeat (sslength ss)
    (setq en (ssname ss i))
    (setq pt_x (car (HT-Get-9pt-Ent en 1)))
    (setq en+pt_lst (cons (list en pt_x) en+pt_lst))
    (setq i (1+ i))
  ) ;repeat
  (setq en+pt_lst (vl-sort en+pt_lst (function (lambda (a b) (< (cadr a)(cadr b))))))
  (mapcar 'car en+pt_lst)
);defun
