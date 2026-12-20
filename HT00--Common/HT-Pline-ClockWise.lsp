;;功  能：判断 -- 多段线 / 直线 / 其它类型的线 --> 是否为逆时针
;;参  数：图元名 或 dxfent
;;返  回：(T (0 1 0 1 0 -1)) / (nil (-1 -1 0 1 0 -1)) / (-1 (0 0))
;;返  回：T   --> 逆时针
;;返  回：nil --> 顺时针
;;返  回：-1  --> 说明线段有问题--> 闭合共线、零长线、单点等
;;返  回：逆时针时  1 为阳角
;;返  回：顺时针时 -1 为阳角
(defun HT-Pline-ClockWise (ename / cj cj_lst cj_sum closed cw ent fg fn fs left_down len lst next p0 p1 p2 pl pl_obj plarc ptlst pts sn v1 v2)
  (if (listp ename)
    (progn
      (setq ent ename)
      (setq ename (cdr (assoc -1 ent)))
    )
    (setq ent (entget ename))
  )
  (setq next T);;是否继续执行
  (cond
    ;;如果是直线
    ((HT-Get-EntTypeCompare ent "LINE")
      (progn
        (setq ptlst (HT-Get-EntDxf ent '(10 11)))
        (setq closed nil)
      )
    )
    ;;如果是多段线
    ((HT-Get-EntTypeCompare ent "LWPOLYLINE")
      (progn
        (setq ptlst  (HT-Get-EntDxf ent 10))
        (setq closed (HT-Curve-IsClosed ent))
        (setq pl t)
      )
    )
    ;;如果是其它类型就暂时先用这个判断，以后再改进
    (t
      (progn
        (setq pts (HT-Get-9pt-Ent ent '(1 3 9 7)));取多段线最小包框的逆时针顶点列表
        (setq pl_obj
          (cond
            ((= (type ename) 'ENAME) (vlax-ename->vla-object ename))
            ((= (type ename) 'VLA-OBJECT) ename)
          );cond
        );setq
        (setq
          lst  (mapcar
                 (function
                   (lambda (x)
                     (vlax-curve-getParamAtPoint
                       pl_obj
                       (vlax-curve-getClosestPointTo pl_obj x)
                     )
                   )
                 );求四个外框顶点在曲线上的最近点，并求出这些点在曲线上的参数值，以此参数值为基础判断曲线的走向
                 pts
               );mapcar
        );setq
        (if (or
              (<= (car lst) (cadr lst) (caddr lst) (cadddr lst))
              (<= (cadr lst) (caddr lst) (cadddr lst) (car lst))
              (<= (caddr lst) (cadddr lst) (car lst) (cadr lst))
              (<= (cadddr lst) (car lst) (cadr lst) (caddr lst))
            );or
          (setq cw T)
          (setq cw nil)
        )
        (setq next nil)
      );progn
    )
    ;(T nil)
  );cond
  ;;是否继续
  (if next
    (progn
      ;;如果为单圆弧多段线，取其中点加入点表
      (if (and
            pl
            (= (setq len (length ptlst)) 2)
            (/= (vla-GetBulge (vlax-ename->vla-object ename) 0) 0)
          )
        (setq ptlst (list
                      (car ptlst)
                      (vlax-curve-getPointAtParam (vlax-ename->vla-object ename) 0.5)
                      (cadr ptlst)
                    )
          plarc T
        )
        (setq plarc nil)
      )
      ;;复制表尾加入表头(作为起点的上一点)
      ;;复制表头加入表尾(作为尾点的下一点)
      (setq pts (append
                  (cons (last ptlst) ptlst)
                  (list (car  ptlst))
                );append
      );setq
      (setq
        sn '() ;顺逆参数表-->初始值设为空表
        fg 0
        fn 0
        fs 0
        cj_lst  nil
        cj_sum  0
        ;;cj_sum2 0
      ) ;setq
      ;;===================================================
      ;;计算线段中每一点的叉积转角方向
      ;;(repeat (- (length pts) 2)--这行代码也可以
      (repeat (length ptlst)
        (setq
          p0 (car   pts)
          p1 (cadr  pts)
          p2 (caddr pts)
          v1 (HT-Vector-Sub   p1 p0)
          v2 (HT-Vector-Sub   p2 p0)
          cj (HT-Vector-Det2V v1 v2)
          pts (cdr pts)
        )
        (setq cj_lst (cons cj cj_lst))
        (cond
          ((equal cj 0 0.1) (setq sn (cons  0 sn)))        ;共线
          ((> cj 0)         (setq sn (cons  1 sn)))        ;逆时针
          ((< cj 0)         (setq sn (cons -1 sn)))        ;顺时针
          (T nil)
        );cond
      ) ;repeat
      (setq sn (reverse sn)) ;表反转与输入列表ptlst对应

      ;;不封闭对象要去除头尾叉积来判断 ，不闭合对象头尾参数加入计算会影响整体趋势判断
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
                  (- (car (vl-sort (mapcar 'car  ptlst) '(lambda (a b)(<= a b)))) 2000)
                  (- (car (vl-sort (mapcar 'cadr ptlst) '(lambda (a b)(<= a b))))  2000)
                )
              )
              (setq v1 (HT-Vector-Sub (car  ptlst) left_down))
              (setq v2 (HT-Vector-Sub (cadr ptlst) left_down))
              (setq cj (HT-Vector-Det2V v1 v2))
              (cond
                ((equal cj 0 0.1) (setq cw -1));共线
                ((> cj 0) (setq cw t));逆时针
                ((< cj 0) (setq cw nil));顺时针
                (T nil)
              )
            )
          )
          ((> cj_sum 0) (setq cw t))
          ((< cj_sum 0) (setq cw nil))
          (T nil)
        )
      )
      (if plarc
        (list cw (list (car sn)(last sn))) ;直线或多段线的返回值
        (list cw sn)                       ;直线或多段线的返回值
      )
    );progn
    (cons cw nil);其它类线段的返回值
  )
);defun_end

