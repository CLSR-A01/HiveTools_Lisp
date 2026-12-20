;;向量的运算

;;两向量相加
;;返回一个向量
(defun HT-Vector-Add (v1 v2)
  (mapcar '+ v1 v2)
)

;;两向量相减
;;参数为向量或点坐标
;;当参数为点坐标时 --> 返回以V2点为原点且指向V1的向量
;;返回一个向量
(defun HT-Vector-Sub  (v1 v2)
  (mapcar '- v1 v2)
)

;;标量乘向量(数乘)
;;返回一个向量 (放大或缩小后的，若S为负数，则方向相反)
(defun HT-Vector-SxV (s v)
  (mapcar (function (lambda (n) (* n s))) v)
)

;;两向量的点积 (内积或数量积)
;;返回一个标量
(defun HT-Vector-DotProduct (v1 v2)
  (apply '+ (mapcar '* v1 v2))
)

;;两个三维向量的叉积 (外积或向量积)
;;返回一个向量
(defun HT-Vector-CrossProduct (u v)
  (list
    (- (* (cadr  u) (caddr v)) (* (caddr u) (cadr  v)))
    (- (* (caddr u) (car   v)) (* (car   u) (caddr v)))
    (- (* (car   u) (cadr  v)) (* (cadr  u) (car   v)))
  )
)

;;线性组合  标量组乘向量组
;;参数为标量列表和向量列表
;;返回一个向量表
(defun HT-Vector-SsxVs (scalars vectors)
  (apply 'mapcar (cons '+ (mapcar 'HT-Vector-SxV scalars vectors)))
)

;;向量的模(二维或三维长度)
(defun HT-Vector-Norm (v)
  (sqrt (apply '+ (mapcar '* v v)))
)

;;单位向量
;;参数：v - 二维或三维向量
;;返回：返回该向量的单位向量
(defun HT-Vector-Unit (v)
  (car (mapcar
         '(lambda (n)
            (if (equal 0.0 n 1e-14)
              nil
              (HT-Vector-SxV (/ 1.0 n) v)
            )
          )
         (list (HT-Vector-Norm v))
       )
  )
)

;;两个2D行向量的叉积(向量V2相对于向量V1的时针方向)
;;参数: 两个点（或者两个向量）
;;返回: 一个数值
;;      为正则是逆时针, 两向量张成的平面的法线向量朝上
;;      为负则是顺时针，两向量张成的平面的法线向量朝下
;;      为零则两向量共线或平行
;;      这个数值是 V1 V2 所构成的平行四边形的面积(即向量构成三角形面积的2倍)
;; 二阶行向量的行列式   命令: (HT-Vector-Det2v '(1 5) '(2 6)) 返回: -4
;; | V11 V12 |
;; | V21 V22 |
(defun HT-Vector-Det2v (v1 v2)
  (-
    (* (car v1) (cadr v2))
    (* (car v2) (cadr v1))
  )
)


;;三阶行向量的行列式
;; | V11 V12 V13 |
;; | V21 V22 V23 |
;; | V31 V32 V33 |
;;命令: (HT-Vector-Det3v '(1 5 1) '(2 6 10) '(3 5 8)) 返回:60
(defun HT-Vector-Det3v (v1 v2 v3)
  (+
    (* (car   v1) (- (* (cadr  v2) (caddr v3)) (* (caddr v2) (cadr  v3))))
    (* (cadr  v1) (- (* (caddr v2) (car   v3)) (* (car   v2) (caddr v3))))
    (* (caddr v1) (- (* (car   v2) (cadr  v3)) (* (cadr  v2) (car   v3))))
  )
)

;;3D向量的旋转
;;旋转一个3D向量或者点90度
;;参数: 一个向量
;;返回: 旋转90度后的向量
(defun HT-Vector-Rot90 (vec)
  (vl-list*
    (- (cadr vec)) (car vec) (cddr vec)
  )
)


;;旋转2D向量到指定角度
;;参数: 一个向量和指定的角度(弧度制 )
;;返回: 旋转后的向量
(defun HT-Vector-Rot2D (v a / c s x y)
  (setq
    c (cos  a)
    s (sin  a)
    x (car  v)
    y (cadr v)
  )
  (list
    (- (* x c) (* y s))
    (+ (* x s) (* y c))
  )
)

