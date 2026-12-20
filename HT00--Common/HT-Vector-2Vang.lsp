;;功  能：返回两向量夹角（弧度制）值域为0~pi 即0~180
;;返  回：返回角度为-->V2相对V1的逆时针方向的旋转角度
(defun HT-Vector-VcAng (v1 v2 / ang vcAng)
  (setq vcAng
    (/
      (HT-Vector-DotProduct v1 v2)               ;向量点积
      (* (HT-Vector-Norm v1) (HT-Vector-Norm v2));模的乘积
    )
  );setq
  ;;vang为1时，0度重合，为-1时180度
  (setq ang (HT-Math-Acos vcAng));ang值域为0~pi 即0~180
  (if (or
        (equal ang 0  1e-8)
        (equal ang pi 1e-8)
      )
    nil
    (setq ang
      (cond
        ((>     (HT-Vector-Det2V v1 v2) 0) ang)
        ((<     (HT-Vector-Det2V v1 v2) 0) (- (* pi 2.0) ang))
        ((equal (HT-Vector-Det2V v1 v2) 0  1e-8) 0)
        (T nil)
      )
    )
  )
  ang
);defun_end
;;算法实现原理
;;两向量夹角的余弦值=两向量的点积/两向量模的乘积(注意是点积不是叉积)
;;公式：V1*V2 = |V1|*|V2|*cosθ


;;==========================================================
;;求两向量夹角方法二
;;利用三角函数的和差公式再求出夹角的正弦值，然后再求反正弦值
;;返回夹角的锐角角度，钝角需要另行判断
(defun HT-Vector-VcAng2 (va vb / al ax ay bl bx by vcAng)
  ;;取向量长度
  (setq
    al (HT-Vector-Norm va)
    bl (HT-Vector-Norm vb)
  )
  ;;向量拆分
  (setq
    ax (car  va)
    ay (cadr va)
  )
  (setq
    bx (car  vb)
    by (cadr vb)
  )
  ;两角差公式sina(a-b)=(sin a * cos b) - (cos a * sin b)
  ;两角和公式sina(a+b)=(sin a * cos b) + (cos a * sin b)
  (setq vcAng (-
               (* (/ ay al) (/ bx bl))
               (* (/ ax al) (/ by bl))
             )
  )
  ;;当va vb零度或180度时vang都返回0，所以可能是0度重合或者180度,需要另行判断
  (HT-Math-Asin vcAng)
) ;defun_end