
;;================================================================================================
;;由于lisp表处理语言的特点，在CAD系统里我们默认将点坐标或向量存储为行向量格式，如: '(a b c ...)
;;================================================================================================

;; 返回: 相加后的矩阵
;; 参数: 两矩阵必须为同型矩阵
;;-----------------------------
(defun HT-Matrix-Add ( m n )
  (mapcar '(lambda ( r s ) (mapcar '+ r s)) m n)
)

;; 返回: 相减后的矩阵
;; 参数: 两矩阵必须为同型矩阵
;;-----------------------------
(defun HT-Matrix-Sub ( m n )
  (mapcar '(lambda ( r s ) (mapcar '- r s)) m n)
)

;; 返回: 转置后的 nxm 矩阵
;; 参数: mxn 矩阵
;;---------------------------
(defun HT-Matrix-Trp ( m )
  (apply 'mapcar (cons 'list m))
)

;; 矩阵相乘
;; 参数:  矩阵必须满足 m = a x b,  q = b x n  即第一矩阵的列数与第二矩阵的行数相同
;; 返回:：axn 类型的矩阵
;;------------------------
(defun HT-Matrix-Mul ( m q )
  (setq q (HT-Matrix-Trp q))
  (mapcar (function (lambda (r) (HT-Matrix-VxM r q))) m)
)


;; 标量乘以矩阵
;; 参数: s - 实数, m - nxn 矩阵
;; 返回: nxn 矩阵
;;-------------------------------
(defun HT-Matrix-SxM ( s m )
  (mapcar (function (lambda ( v )(HT-Vector-SxV s v))) m)
)


;;===============================================================
;;矩阵与向量的运算
;;===============================================================

;; 行向量或点的矩阵变换-->(行向量乘以矩阵)
;; 参数:   v  - 1xn 的 n 维行向量  格式如'(a b c...)
;; 参数:   mat - nxn 矩阵
;; 注意：  -->  仅当用于两矩阵相乘时需将原始矩阵提前转置为 mat (lisp表结构原因,转置后便于mapcar操作)
;; 返回: n 维行向量              格式如'(a b c...)
;;--------------------------------------------------
(defun HT-Matrix-VxM ( v mat )
  (mapcar (function (lambda (r) (apply '+ (mapcar '* v r)))) mat)
)

;; 列向量或点的矩阵变换-->(矩阵乘以列向量)
;; 参数:   m - nxn 矩阵
;; 参数:   v - nx1 的 n 维列向量   格式如'(a b c...) [格式同行向量写法,省得转来转去的]
;; 返回: n 维列向量              格式如'(a b c...)
;; 注意与 HT-Matrix-VxM 的区别，如果操作列向量，矩阵无需转置
;;-----------------------------------------------------------
(defun HT-Matrix-MxV ( m v )
  (mapcar (function (lambda (r) (apply '+ (mapcar '* r v)))) m)
)

;; 刻意将名称分成两个，以免混淆
;; ****************************

;; 返回: 通过4x4矩阵变换后的三维点坐标或三维向量
;; 参数:   pt - 一个三维点或三维向量   mat - 4x4 矩阵
;;-------------------------------------------------
(defun HT-Matrix-PtxM ( pt mat )
  (reverse (cdr (reverse (HT-Matrix-VxM (append pt '(1.0)) mat))))
)


;;===============================================================
;;矩阵的平面和空间变换
;;===============================================================


;; 返回: 返回4x4平移变换矩阵
;; 参数: v - 位移矢量
;;--------------------------------
(defun HT-Matrix-Translation ( v )
  (list
    (list 1. 0. 0. (car   v))
    (list 0. 1. 0. (cadr  v))
    (list 0. 0. 1. (caddr v))
    (list 0. 0. 0. 1.)
  )
)

;; 返回: 返回4x4缩放转换矩阵
;; 参数: cen - 基点,  scale - 缩放比例
;;---------------------------------------
(defun HT-Matrix-Scaling ( cen scale / s)
  (setq s (- 1 scale))
  (list
    (list scale  0.     0.     (* s (car   cen)))
    (list 0.     scale  0.     (* s (cadr  cen)))
    (list 0.     0.     scale  (* s (caddr cen)))
    (list 0.     0.     0.     1.)
  )
)


;; 返回: 4x4二维旋转变换矩阵
;; 参数: cen - 基点,  ang - 旋转角度
;;------------------------------------
(defun HT-Matrix-Rotation ( cen ang / c s x y)
  (setq
    c (cos  ang)
    s (sin  ang)
    x (car  cen)
    y (cadr cen)
  )
  (list
    (list c (- s)   0.   (- x (- (* c x) (* s y))))
    (list s    c    0.   (- y (+ (* s x) (* c y))))
    (list 0.   0.   1.   0.)
    (list 0.   0.   0.   1.)
  )
)


;; 返回: 4x4三维旋转变换矩阵
;; 参数: cen - 基点,  axis - 旋转轴,   ang  - 旋转角度
;;------------------------------------------------------
(defun HT-Matrix-Rotation3D ( cen axis ang / A B C D M N P x y z)
  (setq D (distance '(0 0 0) axis))
  (if (or (< D 1e-8) (zerop ang))
    '((1. 0. 0. 0.) (0. 1. 0. 0.) (0. 0. 1. 0.) (0. 0. 0. 1.))
    (setq N (mapcar '/ axis (list D D D))
      x (car   N)
      y (cadr  N)
      z (caddr N)
      A (cos ang)
      B (sin ang)
      C (- 1 A)
      M (list
          (list
            (+ A (* x x C))
            (-   (* x y C) (* z B))
            (+   (* y B)   (* x z C))
          )
          (list
            (+ (* z B)   (* x y C))
            (+ A         (* y y C))
            (- (* y z C) (* x B))
          )
          (list
            (- (* x z C) (* y B))
            (+ (* x B)   (* y z C))
            (+ A         (* z z C))
          )
        )
      p (mapcar '- cen (HT-Matrix-VxM cen M))
      M (HT-Matrix-DispToMatrix M p)
    )
  )
)



;; 返回: 4x4二维镜像变换矩阵
;; 参数: p1 - 镜像向量第一点, p2 - 镜像向量第二点
;; target - VLA-Object or Point List to transform
;;-----------------------------------------------
(defun HT-Matrix-Reflect ( p1 p2 / a c s x y)
  (setq
    a (angle p1 p2)
    a (+ a a)
  )
  (setq
    c (cos  a)
    s (sin  a)
    x (car  p1)
    y (cadr p1)
  )
  (list
    (list c    s  0. (- x (+ (* c x) (* s y))))
    (list s (- c) 0. (- y (- (* s x) (* c y))))
    (list 0.   0. 1. 0.)
    (list 0.   0. 0. 1.)
  )
)

;; 返回: 4x4三维镜像变换矩阵
;; 参数: p1, p2, p3 - 三点定义的镜像平面
;;------------------------------------
(defun HT-Matrix-Mirror3D ( p1 p2 p3 / m ux uy uz)
  (mapcar
    'set
    '(ux uy uz)
    (HT-Vector-Unit (HT-Vector-CrossProduct (mapcar '- p2 p1) (mapcar '- p3 p1)))
  )
  (setq m (list
            (list (-  1. (* 2. ux ux)) (* -2.       uy ux)  (* -2.       ux uz))
            (list (* -2.       ux uy)  (-  1. (* 2. uy uy)) (* -2.       uy uz))
            (list (* -2.       ux uz)  (* -2.       uy uz)  (-  1. (* 2. uz uz)))
          )
  )
  (HT-Matrix-DispToMatrix m (mapcar '- p1 (HT-Matrix-VxM p1 m)))
)




;; 功能： 某点在块内坐标系统和世界或者用户坐标系统的转换
;; 参数： pt    要变换的点
;;        rlst  用 nentselp 或者 nentsel 得到的表的最后一项
;;        from  坐标系：0, WCS; 1, 当前UCS; 2, 块参照坐标系RCS
;;        to    坐标系：0, WCS; 1, 当前UCS; 2, 块参照坐标系RCS
;;------------------------------------------------------------
(defun HT-Matrix-TransNested ( pt rlst from to / geom)
  (and
    (= 1 from)
    (setq pt (trans pt 1 0))
  )
  (and
    (= 2 to)
    (setq rlst (reverse rlst))
  )
  (and
    (or
      (= 2 from)
      (= 2 to)
    )
    (while rlst
      (setq geom (if (= 2 to)
                   (HT-Matrix-RevRefGeom (car rlst))
                   (HT-Matrix-RefGeom    (car rlst))
                 )
        rlst (cdr rlst)
        pt   (mapcar '+ (HT-Matrix-VxM pt (car geom)) (cadr geom))
      )
    )
  )
  (if (= 1 to)
    (trans pt 0 1)
    pt
  )
)


;; 功能：图块的变换矩阵
;; 参数：块参照的图元名
;; 返回：块参照的变换矩阵
;;-------------------------
(defun HT-Matrix-RefGeom ( ename / elst ang norm mat)
  (setq
    elst (entget ename)
    ang  (cdr (assoc 50  elst))
    norm (cdr (assoc 210 elst))
  )
  (list
    (setq mat
      (HT-Matrix-Mul
        (mapcar (function (lambda (v) (trans v 0 norm T)))
          '((1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0))
        )
        (HT-Matrix-Mul
          (list
            (list (cos ang) (- (sin ang)) 0.0)
            (list (sin ang)    (cos ang)  0.0)
            '(0.0 0.0 1.0)
          )
          (list
            (list (cdr (assoc 41 elst))  0.0  0.0)
            (list 0.0  (cdr (assoc 42 elst))  0.0)
            (list 0.0  0.0  (cdr (assoc 43 elst)))
          )
        )
      )
    )
    (mapcar
      '-
      (trans (cdr (assoc 10 elst)) norm 0)
      (HT-Matrix-VxM
        (cdr (assoc 10 (tblsearch "BLOCK" (cdr (assoc 2 elst)))))
        mat
      )
    )
  )
)


;; 功能：图块的变换矩阵的逆矩阵
;; 参数: 块参照的图元名
;; 返回: 块参照的变换矩阵的逆矩阵
;;---------------------------------
(defun HT-Matrix-RevRefGeom ( ename / entData ang norm mat)
  (setq
    entData (entget ename)
    ang     (- (cdr (assoc 50 entData)))
    norm    (cdr (assoc 210 entData))
  )
  (list
    (setq mat
      (HT-Matrix-Mul
        (list
          (list (/ 1 (cdr (assoc 41 entData))) 0.0 0.0)
          (list 0.0 (/ 1 (cdr (assoc 42 entData))) 0.0)
          (list 0.0 0.0 (/ 1 (cdr (assoc 43 entData))))
        )
        (HT-Matrix-Mul
          (list
            (list (cos ang) (- (sin ang)) 0.0)
            (list (sin ang) (cos ang) 0.0)
            '(0.0 0.0 1.0)
          )
          (mapcar (function (lambda (v) (trans v norm 0 T)))
            '((1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0))
          )
        )
      )
    )
    (mapcar '-
      (cdr (assoc 10 (tblsearch "BLOCK" (cdr (assoc 2 entData)))))
      (HT-Matrix-VxM (trans (cdr (assoc 10 entData)) norm 0) mat)
    )
  )
)


;; 功能：属性的变换矩阵
;; 参数：属性的图元名
;; 返回：属性的变换矩阵
;;---------------------------
(defun HT-Matrix-AttGeom ( ename / ang norm mat elst)
  (setq
    elst (entget ename)
    ang  (cdr (assoc 50 elst))
    norm (cdr (assoc 210 elst))
  )
  (list
    (setq mat
      (mxm
        (mapcar (function (lambda (v) (trans v 0 norm T)))
          '((1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0))
        )
        (list
          (list (cos ang) (- (sin ang)) 0.0)
          (list (sin ang)    (cos ang)  0.0)
          '(0.0 0.0 1.0)
        )
      )
    )
    (trans (cdr (assoc 10 elst)) norm 0)
  )
)


;;=============================================================
;;三点变换矩阵，UCS变换矩阵，图元变换矩阵和通用变换矩阵
;;=============================================================

;; 把位移矢量添加到矩阵中
;; 参数：mat -- 矩阵(3x3)，disp -- 位移矢量
;; 返回：一个4X4的(CAD)标准变换矩阵
;;-------------------------------------------
(defun HT-Matrix-DispToMatrix (mat disp)
  (append
    (mapcar 'append mat (mapcar 'list disp))
    '((0. 0. 0. 1.))
  )
)


;; 从一个坐标系统到另一个坐标系统的变换矩阵
;; 参数：from - 源坐标系, to - 目的坐标系
;; 返回：一个4X4的变换CAD的标准变换矩阵
;;-----------------------------------------
(defun HT-Matrix-Trans (from to)
  (HT-Matrix-DispToMatrix
    (mapcar
      (function (lambda (v) (trans v from to t)))
      '((1. 0. 0.) (0. 1. 0.) (0. 0. 1.))
    )
    (trans '(0 0 0) to from)
  )
)


;; 返回: 4x4的从WCS到UCS变换矩阵
;;--------------------------------
(defun HT-Matrix-W2U () (HT-Matrix-Trans 0 1))


;; 返回: 4x4的从UCS到WCS变换矩阵
;;--------------------------------
(defun HT-Matrix-U2W () (HT-Matrix-Trans 1 0))


;; 通用转换矩阵
;; 参数：  from - 原坐标系，
;;         to   - 目的坐标系，
;;         org  - 目的坐标系的原点相对原坐标系的位置
;;         ang  - 相对于原坐标系的旋转角度
;; 返回：  两个矩阵,
;;         一个是从原坐标系变换到目的坐标系的变换矩阵
;;         一个是从目的坐标系变换到原坐标系的变换矩阵
;;-------------------------------------------------
(defun HT-Matrix-Trans1 (from to org ang / mat rot inv cen)
  (setq mat (mapcar (function (lambda (v) (trans v from to T)))
              '((1. 0. 0.) (0. 1. 0.) (0. 0. 1.))
            )
  )
  (if (not (equal ang 0 1e-14))
    (setq rot (list
                (list (cos ang) (- (sin ang)) 0.)
                (list (sin ang)    (cos ang)  0.)
                (list 0. 0. 1.)
              )
      mat (HT-Matrix-Mul mat rot)
    )
  )
  (setq cen (trans org to from))
  (setq inv (HT-Matrix-Trp mat))
  (list
    (HT-Matrix-DispToMatrix inv (HT-Matrix-VxM (mapcar '- cen) inv))         ;from->to (trans pt from to)
    (HT-Matrix-DispToMatrix mat cen)                                         ;to->from (trans pt to from)
  )
)


;; 通过坐标系原点和两个坐标轴矢量定义的变换矩阵
;; Args：  org  - 坐标系原点，
;;         vx   - 坐标系X 方向，
;;         vy   - 坐标系y 方向
;; Return：两个矩阵，
;;         一个是该坐标系的变换矩阵，
;;         一个是其逆矩阵
;;----------------------------------------
(defun HT-Matrix-2VMatrix (org vx vy / vz rot)
  (if (or
        (equal vx '(0 0 0) 1e-14)
        (equal vy '(0 0 0) 1e-14)
      )
    '((1. 0. 0. 0.) (0. 1. 0. 0.) (0. 0. 1. 0.) (0. 0. 0. 1.))
    (progn
      (setq vx  (HT-Vector-Unit vx))                                         ;X Axis
      (setq vy  (HT-Vector-Unit vy))                                         ;Y Axis
      (setq vz  (HT-Vector-Unit (HT-Vector-Mul vx vy)))                      ;Z Axis
      (setq vy  (HT-Vector-Unit (HT-Vector-Mul vz vx)))                      ;Y Axis
      (setq rot (list vx vy vz))                                             ;Rotation matrix
      (list                                                                  ;Inverse Rotation matrix
        (HT-Matrix-DispToMatrix     (HT-Matrix-Trp rot) org)                 ;The transformation matrix from UCS to WCS
        (HT-Matrix-DispToMatrix rot (HT-Matrix-VxM (mapcar '- org) rot))     ;The transformation matrix from WCS to UCS
      )
    )
  )
)


;; 通过坐标系原点和坐标系上另外两点定义的变换矩阵
;; Args：  P1 - 坐标系原点，
;;         P2 - 坐标系的第2点
;;         P3 - 坐标系的第3点
;; Return：两个矩阵，
;;         一个是该坐标系的变换矩阵，
;;         一个是其逆矩阵
;;-----------------------------------------------------------
(defun HT-Matrix-3PMatrix (p1 p2 p3)
  (HT-Matrix-2VMatrix P1 (mapcar '- p2 p1) (mapcar '- p3 p1))
)


;; 平齐实体的变换矩阵
;; 参数：Ent - 实体名
;; 返回：平齐这个实体的变换矩阵和它的逆矩阵
;;-----------------------------------------
(defun HT-Matrix-EntityMatrix (ent / an cen dxf obj z)
  (setq dxf (entget ent))
  (if (setq cen (cdr (assoc 10 dxf)))                        ;Insertpoint,center or startpoint,etc.
    (if (null (caddr cen))
      (setq cen (append cen '(0.0)))
    )
    (setq cen '(0 0 0))
  )
  (setq obj (vlax-ename->vla-object ent))
  (if (and
        (vlax-property-available-p   obj  'elevation)
        (wcmatch (vla-get-objectname obj) "*Polyline")
      )
    (setq
      z   (vla-get-elevation obj)
      cen (list (car cen) (cadr cen) (+ (caddr cen) z))
    )
  )
  (if (vlax-property-available-p obj 'rotation)
    (setq an (vla-get-rotation obj))
    (setq an 0)
  )
  (HT-Matrix-Trans1 0 ent cen an)     ;return two matrices, the first is WCS->OCS, the second is OCS->WCS
)

;; 返回: 通用轴测投影旋转变换矩阵
;; 等角投影: a = (/ pi 4),  b = (atan (- (sqrt 2)))
;; 参数      a - 关于纵轴的旋转角度
;;           b - 关于横轴的旋转角度
;;-----------------------------------------------------------
(defun HT-Matrix-ISO (a b / ca sa cb sb)
  (setq
    ca (cos a)
    sa (sin a)
    cb (cos b)
    sb (sin b)
  )
  (list
    (list ca        (- sa)    0      0)
    (list (* sa cb) (* ca cb) (- sb) 0)
    (list (* sa sb) (* ca sb) cb     0)
    (list 0 0 0 1)
  )
)
