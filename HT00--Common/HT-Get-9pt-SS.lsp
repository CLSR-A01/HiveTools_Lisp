;;功  能：取选择集的WCS最小包围盒9点坐标
;;参  数：选择集 取点索引号/索引号列表
;;返  回：指定索引号的点坐标或点坐标列表
(defun HT-Get-9pt-SS (ss index / en ename i n obj p p1 p2 p3 p4 p5 p6 p7 p8 p9 pn pt pt_lst s1 ss_lst ss1_lst ss2 xx yy)
  (if ss
    (progn
      ;;分离ray xline单独计算坐标
      (setq
        ss_lst (HT-SS->List ss)
        ss1_lst '()
        ss2 (ssadd)
        pn '()
        n 0
      ) ;setq

      (repeat (length ss_lst)
        (setq ename (nth n ss_lst)
          en (cdr (assoc 0 (entget ename)))
        );setq
        (if (or (= en "RAY")(= en "XLINE"))
          (setq ss1_lst (cons ename ss1_lst))
          (ssadd ename ss2)
        )
        (setq n (1+ n))
      ) ;repeat

      ;;如果有射线，先取其坐标
      (if ss1_lst
        (progn
          (setq i 0);setq
          (while (setq ename (nth i ss1_lst))
            (setq p (cdr (assoc '10 (entget ename))))
            (setq p1 (list (- (car p) 0.01) (- (cadr p) 0.01) 0.0))
            (setq p9 (list (+ (car p) 0.01) (+ (cadr p) 0.01) 0.0))
            (setq pt (list p1 p9))
            (setq pn (append pt pn))
            (setq i (1+ i))
          );while
        );progn
      ) ;if_1

      (if (> (sslength ss2) 0)
        (progn
          (setq i -1)
          (while (setq s1 (ssname ss2 (setq i (1+ i))))
            (setq obj (vlax-ename->vla-object s1))
            (vlax-invoke-method obj "getboundingbox" 'p1 'p9)
            (setq pt (list (vlax-safearray->list p9) (vlax-safearray->list p1)))
            (setq pn (append pt pn))
          ) ;while
        )
      )

      (progn
        (setq xx (mapcar 'car pn)
          yy (mapcar 'cadr pn)
        );setq
        (setq
          p1 (list (car (vl-sort xx '<)) (car (vl-sort yy '<)) 0.0)
          p9 (list (car (vl-sort xx '>)) (car (vl-sort yy '>)) 0.0)
        );setq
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
      )


      (setq pt_lst (list p1 p2 p3 p4 p5 p6 p7 p8 p9))
      (if (listp index)
        (mapcar '(lambda (x)(nth (- x 1) pt_lst)) index)
        (nth (- index 1) pt_lst)
      );返回指定索引号的点坐标或点坐标列表


    );progn
  );if
)