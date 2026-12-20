;;; grread捕捉子函数 返回给定点的捕捉点
;;; pt为光标点
;;; 返回：如果有捕捉点则返回捕捉点，无则返回光标点
(defun HT-Get-GrreadPt (pt / color d h k lst nearpt nearpt2 osmo pt1 pt2 pt3 pt4 pt5 ptx pty)
  (redraw)
  (if (< (getvar "osmode") 16384)
    (progn
      (setq
        color (vla-get-autosnapmarkercolor (vla-get-drafting (vla-get-preferences (vlax-get-acad-object))))
        h     (/ (getvar "viewsize") (cadr (getvar "screensize")))
        d     (getvar "pickbox")
        lst   (list (* d h) (* (- d 0.5) h) (* (+ d 0.5) h))
        k     (* 1.5 d h)
      )
      ;;用所有模式取点
      (if (setq nearpt (osnap pt "_end,_mid,_cen,_nod,_qua,_int,_ins,_per,_tan,_nea,_qui,_app,_ext,_par"))(setq osmo 1))
      ;;判断取点所用模式，以便绘制捕捉框
      (if (and (setq nearpt2 (osnap pt "_nea")) (equal nearpt nearpt2 k)) (setq osmo 2))
      (if (and (setq nearpt2 (osnap pt "_mid")) (equal nearpt nearpt2 k)) (setq osmo 3))
      (if (and (setq nearpt2 (osnap pt "_int")) (equal nearpt nearpt2 k)) (setq osmo 4))
      (if (and (setq nearpt2 (osnap pt "_per")) (equal nearpt nearpt2 k)) (setq osmo 5))
      (if (and (setq nearpt2 (osnap pt "_end")) (equal nearpt nearpt2 k)) (setq osmo 1))
    )
  )
  (if nearpt
    (progn
      (setq
        ptx (car  nearpt)
        pty (cadr nearpt)
      )
      (foreach x lst
        (setq
          pt1 (list (- ptx x) (- pty x))
          pt2 (list (+ ptx x) (- pty x))
          pt3 (list (+ ptx x) (+ pty x))
          pt4 (list (- ptx x) (+ pty x))
          pt5 (list ptx (+ pty x))
        )
        (cond
          ((= osmo 1) (grvecs (list color pt1 pt2 pt2 pt3 pt3 pt4 pt4 pt1))) ;;端点模式
          ((= osmo 2) (grvecs (list color pt1 pt2 pt2 pt4 pt3 pt4 pt3 pt1))) ;;最近点模式
          ((= osmo 3) (grvecs (list color pt1 pt2 pt2 pt5 pt5 pt1)))         ;;中点模式
          ((= osmo 4) (grvecs (list color pt1 pt3 pt2 pt4)))           ;;交点模式
          ((= osmo 5) (grvecs (list color pt1 pt2 pt1 pt4)))           ;;垂足模式
        )
      )
      (setq pt nearpt)
    )
  )
  pt
)