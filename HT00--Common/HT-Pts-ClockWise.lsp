;;功  能：判断 -- 点表 -- 是否为逆时针
;;参  数：点表 -->必须为两层嵌套列表即((0 0 0))
;;参  数：闭合状态(T/nil)
;;返  回：(T (0 1 0 1 0 -1)) / (nil (-1 -1 0 1 0 -1)) / (-1 (0 0))
;;返  回：T   --> 逆时针
;;返  回：nil --> 顺时针
;;返  回：-1  --> 说明线段有问题--> 闭合共线、零长线、单点等
;;返  回：逆时针时  1 为阳角
;;返  回：顺时针时 -1 为阳角
(defun HT-Pts-ClockWise (pt_lst closed / cj cj_lst cj_sum cj_sum2 cw fg fn fs left_down p0 p1 p2 pts sn v1 v2)
  (if pt_lst
    (progn
      ;;如果表为单点表就复制点坐标
      (if (= (length pt_lst) 1)
        (setq pt_lst (cons (car pt_lst) pt_lst))
      )
      ;;
      ;;复制表尾加入表头(作为起点的上一点)
      ;;复制表头加入表尾(作为尾点的下一点)
      (setq pts (append
                  (cons (last pt_lst) pt_lst)
                  (list (car pt_lst))
                )
      );setq
      (setq sn '()) ;顺逆参数表-->初始值设为空表
      (setq
        fg 0    ;;共线顶点数量
        fn 0    ;;逆时针顶点数量
        fs 0    ;;顺时针顶点数量
        cj_lst  nil
        cj_sum  0
        ;;  cj_sum2 0

      ) ;setq
      ;;===================================================
      ;;计算线段中每一点的叉积转角方向
      ;;(repeat (- (length pts) 2)--这行代码也可以
      (repeat (length pt_lst)
        (setq
          p0 (car   pts)
          p1 (cadr  pts)
          p2 (caddr pts)
          v1 (HT-Vector-Sub    p1 p0)
          v2 (HT-Vector-Sub    p2 p0)
          cj (HT-Vector-Det2V  v1 v2)
          pts (cdr pts)
        ) ;setq
        (setq cj_lst (cons cj cj_lst))
        (cond
          ((equal cj 0 1e-6) (setq sn (cons 0 sn)));共线
          ((> cj 0) (setq sn (cons  1 sn)));逆时针
          ((< cj 0) (setq sn (cons -1 sn)));顺时针
          (t nil)
        );cond
      ) ;repeat
      (setq sn (reverse sn)) ;表反转与输入列表ptlst对应

      ;;不闭合对象要去除头尾叉积来判断 ，不闭合对象头尾参数加入计算会影响整体趋势判断
      (setq cj_sum  (apply '+ (mapcar '(lambda (x) (/ x 2)) (append (cdr cj_lst) (cdr (reverse cj_lst))))))
      ;;(setq cj_sum2 (apply '+ (mapcar '(lambda (x) (/ x 2)) cj_lst)))  ;;暂时不用，
      ;;===================================================
      ;;***************************************************
      ;;顺逆判断
      (if closed
        ;;闭合情况下
        (progn
          (foreach x sn
            (cond
              ((= x  0) (setq fg (1+ fg)))
              ((= x  1) (setq fn (1+ fn)))
              ((= x -1) (setq fs (1+ fs)))
            )
          );foreach
          (if (= fn fs 0)
            ;;闭合共线(说明线段重叠有问题就不进行方向识别了)
            (setq cw -1)
            ;;闭合不共线
            (if (> fn fs)
              (setq cw t)
              (setq cw nil)
            )
          );if
        ) ;progn_1
        ;;***************************************************
        ;;不闭合情况下
        (cond
          ;;如果叉积和为零，说明为直线或多点共线
          ;;让其处于坐标系的第一象限来判断顺逆
          ((equal cj_sum 0.0 0.1)
            (progn
              (setq left_down
                (list
                  (- (car (vl-sort (mapcar 'car  pt_lst) '(lambda (a b)(<= a b)))) 2000)
                  (- (car (vl-sort (mapcar 'cadr pt_lst) '(lambda (a b)(<= a b))))  2000)
                )
              )
              (setq v1 (HT-Vector-Sub (car  pt_lst) left_down))
              (setq v2 (HT-Vector-Sub (cadr pt_lst) left_down))
              (setq cj (HT-Vector-Det2V v1 v2))
              (cond
                ((equal cj 0 0.1) (setq cw -1));共线
                ((> cj 0) (setq cw T));逆时针
                ((< cj 0) (setq cw nil));顺时针
                (T nil)
              )
            )
          )
          ((> cj_sum 0) (setq cw t))
          ((< cj_sum 0) (setq cw nil))
          (T nil)
        )
      );if
      (list cw sn)
    )
    (list -1 nil)
  )
);defun_end

