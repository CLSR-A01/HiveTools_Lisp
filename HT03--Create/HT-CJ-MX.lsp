;;自动描直线段为整体多段线
(defun HT-CJ-MX (/ a en en1 en2 ent flag last_ename len lx_pt lx_pt1 lx_pt2 new_en newpl_pt pt1 pt2 s1 ss start_pt)
  (vl-load-com)
  (setq htg-*error*-bak *error*)
  (defun *error* (msg)
    (setq *error* htg-*error*-bak)
    (setvar "osmode" htg_os)
    (vla-endundomark htg_doc)
    (setvar "nomutt" 0)
    (setvar "cmdecho" 1)
    (print msg)
  )

  (setvar "cmdecho" 0)
  (if (null htg_doc)(setq htg_doc (vla-get-activedocument (vlax-get-acad-object))))
  (vla-startundomark htg_doc)
  (if (< (setq htg_os (getvar "osmode")) 16384)
    (setvar "osmode" (+ htg_os 16384))
  )
  (setq last_ename (entlast))
  (princ "--自动描线（直线描成多段线）")
  (setq s1 (ssget '((0 . "line"))))
  (setq start_pt (getpoint "请指定描图起点方向(指定起点最近点即可)："))
  (setq start_pt (list (car start_pt)(cadr start_pt)));取二维坐标

  (setq en  (ssname s1 0));取直线的图元名
  (setq ent (entget en));取直线的组码值

  (setq newpl_pt '());设新多段线顶点坐标列表为空

  (setq pt1 (list (cadr (assoc 10 ent))(caddr (assoc 10 ent))));取直线起点二维坐标
  (setq pt2 (list (cadr (assoc 11 ent))(caddr (assoc 11 ent))));取直线终点二维坐标

  ;;将点加入新一顶点列表
  (if (< (distance start_pt pt1) (distance start_pt pt2))
    (progn (setq newpl_pt (cons pt1 newpl_pt))(setq lx_pt pt2 ))
    (progn (setq newpl_pt (cons pt2 newpl_pt))(setq lx_pt pt1 ))
  );判断起点的直线方向并取点

  (setq lx_pt2 (polar lx_pt (/ (* 45 pi) 180) 0.5));计算窗交选择的两点; 用栏选有精度问题
  (setq lx_pt1 (polar lx_pt (/ (* 225 pi) 180) 0.5));计算窗交选择的两点

  (while lx_pt  ;;如果栏选点不为空，继续执行选择将端点加入点表
    (setq ss (ssget "_c" lx_pt1 lx_pt2 '((0 . "line"))))
    (if (= (sslength ss) 2)
      (progn
        (setq en1 (ssname ss 0))
        (setq en2 (ssname ss 1))
        (if (equal en1 en)
          (setq new_en en2
            en en2)
          (setq new_en en1
            en en1)
        );判断哪个是新加入的对象

        (setq ent (entget new_en))
        (setq pt1 (list (cadr (assoc 10 ent))(caddr (assoc 10 ent))));取端点二维坐标
        (setq pt2 (list (cadr (assoc 11 ent))(caddr (assoc 11 ent))));取端点坐标

        (if (< (distance lx_pt pt1)(distance lx_pt pt2))
          (progn (setq newpl_pt (cons pt1 newpl_pt))(setq lx_pt pt2 ))
          (progn (setq newpl_pt (cons pt2 newpl_pt))(setq lx_pt pt1 ))
        );判断起点的直线方向并取点

        (setq lx_pt2 (polar lx_pt (/ (* 45 pi) 180) 0.5));计算窗交选择的两点; 用栏选有精度问题
        (setq lx_pt1 (polar lx_pt (/ (* 225 pi) 180) 0.5));计算窗交选择的两点
      );progn
      (progn
        (setq newpl_pt (cons lx_pt newpl_pt))
        (setq lx_pt nil)
      );progn
    );判断循环是否继续，如果不继续侧将最后一点加入多段线点表
  );while

  (setq newpl_pt (reverse newpl_pt))
  (setq newpl_pt (mapcar '(lambda(x) (cons 10 x)) newpl_pt))
  (setq len (length newpl_pt))

  (command "rectang" lx_pt1 lx_pt2 "")
  ;建立新的多段线
  (entmake
    (append
      (list
        '(0 . "lwpolyline")
        '(100 . "acdbentity")
        '(100 . "acdbpolyline")
        '(8 . "ZMR_001")
        (cons 90 len)
        '(70 . 0)
      )
      newpl_pt
    )
  );entmake
  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)

