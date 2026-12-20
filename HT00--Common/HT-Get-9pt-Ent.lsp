;;功  能：取单个实体对象的 WCS 最小包围盒 9 点坐标
;;参  数：图元名 / dxfent  取点索引号 / 索引号列表
;;返  回：点坐标表 或者 点坐标嵌套列表
(defun HT-Get-9pt-Ent (ename index / en ent MaxPT MinPT p p1 p2 p3 p4 p5 p6 p7 p8 p9 pt_lst)
  (if (listp ename)
    (progn
      (setq ent ename)
      (setq ename (cdr (assoc -1 ent)))
    )
    (setq ent (entget ename))
  )
  (setq en (cdr (assoc '0 ent)))
  (if (or (= en "RAY")(= en "XLINE"))
    (progn
      (setq p (cdr (assoc '10 ent)))
      (setq p1 (list (- (car p) 0.01) (- (cadr p) 0.01) (caddr p)))
      (setq p9 (list (+ (car p) 0.01) (+ (cadr p) 0.01) (caddr p)))
    );progn_1
    (progn
      (setq ename (cond
                    ((= (type ename) 'ENAME) (vlax-ename->vla-object ename))
                    ((= (type ename) 'VLA-OBJECT) ename)
                  );cond
      );setq
      (vla-getboundingbox ename 'MinPT 'MaxPT)
      (setq p1 (vlax-safearray->list MinPT)
        p9 (vlax-safearray->list MaxPT)
        p1 (list (car p1) (cadr p1) 0.0)
        p9 (list (car p9) (cadr p9) 0.0)
      );setq
    );progn_2
  );if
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
