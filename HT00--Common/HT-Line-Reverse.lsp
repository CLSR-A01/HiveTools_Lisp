;;直线首尾点互换
(defun HT-Line-Reverse (ename / ent ent_end ent_mod ent_start new_ent_mod pt_ls pt1 pt2)
  (if (listp ename)
    (setq ent ename)
    (setq ent (entget ename))
  )
  (setq
    ent_start (vl-remove-if     '(lambda(x)(member (car x) '(10 11 210))) ent)  ;取头部
    ent_mod   (vl-remove-if-not '(lambda(x)(member (car x) '(10 11)))     ent)  ;取修改部分
    ent_end   (assoc 210 ent)  ;取尾部
  ) ;setq

  (setq
    pt1 (cdar ent_mod)
    pt2 (cdadr ent_mod)
    pt_ls pt1
    pt1 pt2
    pt2 pt_ls
    new_ent_mod (list (cons 10 pt1) (cons 11 pt2))
  )
  (setq ent (append ent_start new_ent_mod (list ent_end)))
  (if (null (entmod ent))
    nil
    t
  )
);defun_end