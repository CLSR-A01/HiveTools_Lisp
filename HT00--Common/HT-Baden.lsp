;;两头加宽
(defun HT-Baden (obj width1 width2 / pt_temp pts safearray_temp v v_index v1)
  (setq pts (HT-Get-Coordinates obj))
  (setq v (HT-Vector-Unit (HT-Vector-Sub (nth 3 pts) (nth 0 pts))))
  (setq v_index 0)
  (foreach xx pts
    (if (or (= v_index 0) (= v_index 1))
      (setq v1 (HT-Vector-SxV width1 v))
      (setq v1 (HT-Vector-SxV width2 v))
    )

    (setq pt_temp (HT-Vector-add (nth v_index pts) v1))
    (setq safearray_temp (vlax-make-safearray vlax-vbDouble '(0 . 1)))
    (vlax-safearray-put-element safearray_temp 0 (nth 0 pt_temp))
    (vlax-safearray-put-element safearray_temp 1 (nth 1 pt_temp))
    (vla-put-Coordinate obj v_index safearray_temp) ;;注意LWPOLYLINE获取的点是二维坐标点，这里不能使用三维变体
    (setq v_index (1+ v_index))
  )
);defun_end