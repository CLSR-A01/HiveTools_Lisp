;;功  能：多段线首尾点互换并反向
;;参  数：图元名 / dxfent
;;返  回：更新成功返回T
(defun HT-Pline-Reverse (ename / aa bhjc ent ent_end ent_mod ent_start kd1 kd1_new kd2 kd2_new n new_ent_mod pts tu)
  (if (listp ename)
    (setq ent ename)
    (setq ent (entget ename))
  )
  (setq
    ent_start (vl-remove-if     '(lambda(x)(member (car x) '(10 40 41 42 210))) ent)  ;取头部
    ent_mod   (vl-remove-if-not '(lambda(x)(member (car x) '(10 40 41 42)))     ent)  ;取修改部分
    ent_end   (assoc 210 ent)  ;取尾部
  ) ;setq
  (if (HT-Curve-IsClosed ent)  ;闭合检查
    (setq bhjc T)
    (setq bhjc nil)
  )
  (setq
    pts '()
    kd1 '()
    kd2 '()
    tu  '()
  )
  (foreach x ent_mod
    (cond
      ((= (car x) 10) (setq pts (cons x pts)))  ;点坐标列表反转，首尾点变换
      ((= (car x) 40) (setq Kd1 (cons x kd1)))  ;起点宽度列表反转
      ((= (car x) 41) (setq Kd2 (cons x kd2)))  ;终点宽度列表反转
      ((= (car x) 42) (setq tu  (cons (cons 42 (- (cdr x))) tu)))  ;凸度列表反转
      (T nil)
    )
  )
  (setq
    kd2_new (mapcar '(lambda(x)(cons 41 (cdr x))) kd1)  ;起点-->变-->终点宽度
    kd1_new (mapcar '(lambda(x)(cons 40 (cdr x))) kd2)  ;终点-->变-->起点宽度
  )
  (if bhjc   ;;闭合时将最后一点变为首点，否则将宽度、凸度表的头部放至尾部
    (setq
      pts (append (list (last pts)) (reverse (cdr (reverse pts))))
      kd1 kd1_new
      kd2 kd2_new
    ) ;setq
    ;;非闭合对象第N点反向后的参数值为第N-1点的参数值的反转数
    (setq
      kd1 (append (cdr kd1_new)(list (car kd1_new)))  ;头放至尾部
      kd2 (append (cdr kd2_new)(list (car kd2_new)))  ;头放至尾部
      tu  (append (cdr tu)     (list (car tu)))       ;头放至尾部
    ) ;setq
  )
  (setq
    new_ent_mod '()
    n 0
  )
  ;;点表、宽度表、凸度表合并
  (repeat (length pts)
    (setq
      aa (list (nth n pts) (nth n kd1)(nth n kd2)(nth n tu))
      new_ent_mod (append new_ent_mod aa)
      n (1+ n)
    );setq
  ) ;repeat
  (setq ent (append ent_start new_ent_mod (list ent_end)))
  (if (null (entmod ent))
    nil
    t
  )
);defun
