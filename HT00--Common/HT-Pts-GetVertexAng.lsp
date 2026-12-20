;;功  能：获取点表连线多边形的内角->角度列表 (注意：内含节点去重，因为计算角度除数不能为0)
;;参  数：点表
;;返  回: 成功-->返回角度值列表-->点表-->逆时针时返回外角值，顺时针时返回内角值，失败返回nil
;;返  回: 如需余角值-->用(2*pi - 弧度) 返回值为弧度制
(defun HT-Pts-GetVertexAng (pt_lst / ang p0 p1 p2 pts sn v1 v2)
  ;;
  (if (and
        (listp (car pt_lst)) ;排除一个点的列表
        (not (and (= (length pt_lst) 2)(equal (car pt_lst) (cadr pt_lst))));排除仅有两个点且两点重合的列表
      )
    (progn
      (setq pt_lst (HT-List-RemoveRepeat pt_lst));去重
      ;;复制表尾加入表头(作为起点的上一点)
      ;;复制表头加入表尾(作为尾点的下一点)
      (setq pts (append
                  (cons (last pt_lst) pt_lst)
                  (list (car  pt_lst))
                );append
      );setq
      (setq sn '()) ;角度参数表-->初始值设为空表
      (repeat (length pt_lst)
        (setq
          p0 (car  pts)
          p1 (cadr  pts);当前点
          p2 (caddr pts)
          v1 (HT-Vector-Sub p0 p1) ;以p1为原点计算上一点矢量
          v2 (HT-Vector-Sub p2 p1) ;以p1为原点计算下一点矢量
          pts (cdr pts)
        )
        (setq ang (HT-Vector-VcAng v1 v2))
        (setq sn (cons ang sn))
      );repeat
      (reverse sn)
    )
    nil
  )
)

