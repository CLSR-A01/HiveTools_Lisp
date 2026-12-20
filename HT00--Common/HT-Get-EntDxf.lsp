;;功  能：获取指定dxf组码值或扩展数据--(已去掉组码前缀)
;;参  数：图元名/dxfent  dxf组码/组码表
;;示  例: (HT-Get-EntDxf en 70) 返回值：1
;;示  例: (HT-Get-EntDxf en '(-1 0 8 10))
;;返  回：(<图元名: -28ce558> "LWPOLYLINE" "ZMR_002" ((471219.0 430845.0) (481846.0 430845.0)))
(defun HT-Get-EntDxf (ename code_lst / ent dxf_data)
  (if (listp ename)
    (setq ent ename)
    (setq ent (entget ename '("*")));根据图元名取得对象的所有dxf组码的信息表。
  )
  (setq dxf_data (function (lambda (lst key / l)
                           (setq l (vl-remove-if-not '(lambda (x) (= (car x) key)) lst))
                           (if (= (length l) 1)
                             (cdar l)
                             (mapcar 'cdr l)
                           );if
                         );lambda
               );function
  );setq
  (if (listp code_lst)
    (mapcar (function (lambda (x) (apply dxf_data (list ent x)))) code_lst);如果code为列表，则循环代入getdxf函数求值
    (apply dxf_data (list ent code_lst))
  );if
) ;defun

