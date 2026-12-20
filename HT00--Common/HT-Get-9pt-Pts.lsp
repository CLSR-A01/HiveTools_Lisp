;;功  能：取点表的最小包围盒9点坐标
;;参  数：点表 取点索引号/索引号列表
;;返  回：指定索引号的点坐标或点坐标列表
(defun HT-Get-9pt-Pts (pts index / en ent MaxPT MinPT p p1 p2 p3 p4 p5 p6 p7 p8 p9 pt_lst pts1 pts2)

  (setq pts1 (vl-sort pts '(lambda (a b) (< (car a) (car b)))))
  (setq pts2 (vl-sort pts '(lambda (a b) (< (cadr a) (cadr b)))))
  (setq p1 (list (car (car pts1))  (cadr (car pts2)) 0.0))
  (setq p9 (list (car (last pts1)) (cadr (last pts2)) 0.0))
  (setq
    p5 (HT-Get-Midpoint p1 p9)
    p3 (if (< (car p9) (car p1))
         (list (car p1) (cadr p9) 0.0)
         (list (car p9) (cadr p1) 0.0)
       );if
    p7 (if (< (car p9) (car p1))
         (list (car p9) (cadr p1) 0.0)
         (list (car p1) (cadr p9) 0.0)
       );if
    p2 (HT-Get-Midpoint p1 p3)
    p4 (HT-Get-Midpoint p1 p7)
    p6 (HT-Get-Midpoint p3 p9)
    p8 (HT-Get-Midpoint p7 p9)

  );setq
  (setq pt_lst (list p1 p2 p3 p4 p5 p6 p7 p8 p9))
  (if (listp index)
    (mapcar '(lambda (x)(nth (- x 1) pt_lst)) index)
    (nth (- index 1) pt_lst)
  );返回指定索引号的点坐标或点坐标列表
)
;;end main program
