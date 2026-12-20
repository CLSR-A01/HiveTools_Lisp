;;十进制角度转弧度
(defun HT-Math-AngtoRad (ang)
  (/ (* ang pi) 180.0)
)
;;弧度转十进制角度
(defun HT-Math-RadtoAng (rad)
  (/ (* rad 180.0) pi)
)

;;======================================================================
;;返回rad的正弦
(defun HT-Math-Sin (rad)
  (sin rad)
)

;;返回rad的余弦
(defun HT-Math-Cos (rad)
  (cos rad)
)

;;返回num的反正弦(返回角度<弧度制>)
;;定义域为-1-->1
;;值域为-pi/2-->pi/2 即-90至90度
(defun HT-Math-Asin (num)
  (if (or (equal num 1 1e-8)(equal num -1 1e-8))
    (atan num 0);即pi/2 正负取决于num的正负
    (atan (/ num (sqrt (- 1.0 (* num num)))))
  )
)

;;返回num的反余弦(返回角度<弧度制>)
;;定义域为-1-->1
;;值域为0-->pi 即0至180度
(defun HT-Math-Acos (num)
  (cond
    ((equal num 1 1e-8) 0)
    ((equal num 0 1e-8)(atan 1 0))
    ((equal num -1 1e-8) pi)
    (T (- (/ pi 2.0) (atan (/ num (sqrt (- 1.0 (* num num)))))))
  )
)

;;正切
;;参数： 角度(rad弧度形式)
(defun HT-Math-Tan (rad)
  (/ (sin rad)(cos rad))
)

;;余切
;;参数： 角度(rad弧度形式)
(defun HT-Math-Ctan (rad)
  (/ (cos rad) (sin rad))
)

;;反正切
;;参数： 角度(rad弧度形式)
(defun HT-Math-Atan (rad)
  (atan rad)
)

;;反余切
(defun HT-Math-Actan (rad)
  (- (/ pi 2.0) (atan rad))
)

;;======================================================================
;;双曲正弦函数
(defun HT-Math-Sinh (rad) (* 0.5 (- (exp rad) (exp (- rad)))))

;;双曲余弦函数
(defun HT-Math-Cosh (rad) (* 0.5 (+ (exp rad) (exp (- rad)))))

;;双曲正切函数
(defun HT-Math-Tanh (rad) (/ (- (Exp rad)(Exp (- rad))) (+ (Exp rad)(Exp (- rad)))))

;;角度的余割值
(defun HT-Math-Csc (rad) (/ 1.0 (sin rad)))

;;角度的正割值
(defun HT-Math-Sec (rad) (/ 1.0 (cos rad)))

;;反余割
;; 返回的是扩展值域[-π, π] 
(defun HT-Math-Acsc (x)
  (+
    (atan (/ 1.0 (sqrt (- (* x x) 1.0))))
    (* (/ pi 2.0) (- (if (< x 0) (- 1.0) (+ 1.0)) 1.0))
  )
)

;;反正割
;; 返回的是扩展值域[-π, π] 
(defun HT-Math-Asec (x)
  (+
    (atan (sqrt (- (* x x) 1.0)))
    (* (/ pi 2.0)(- (if (< x 0) (- 1.0) (+ 1.0)) 1.0)))
)

;;======================================================================
;;立方根
(defun HT-Math-CubeRoot (num) (expt num (/ 1 3.0)))

;;余弦定理 边长1 边长2 夹角
(defun HT-Math-CosineTheorem (b c ang)
  (sqrt (+ (* b b) (* c c) (* -2.0 b c (cos (HT-Math-AngtoRad ang)))))
)

;;以X为底的Y次幂的值
(defun HT-Math-Expt (x y)
  (expt x y)
)

;;计算num的对数
(defun HT-Math-Log (num) (if (> num 0) (/ (log num) (log 10) 1.0) nil))

;;计算X的自然对数
(defun HT-Math-NatLog (num)
  (log num)
)

;;四舍五入取整
(defun HT-Math-Rounded (num)
  (fix (+ num 0.5))
)










