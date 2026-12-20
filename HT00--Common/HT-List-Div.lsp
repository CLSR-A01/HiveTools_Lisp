;;功 能： 列表拆分
;;参 数： 点表 子表数量
;;示 例： (HT-List-Div '(0 1 2 3 4 5 6 7 8 9) 3)
;;返 回:  ((0 1 2) (3 4 5) (6 7 8) (9))
(defun HT-List-Div (pts num / n1 n2)
  (while (> (length pts) num)
    (repeat num
      (setq
        n1  (cons (car pts) n1)
        pts (cdr pts)
      )
    )
    (setq n2 (cons (reverse n1) n2)
      n1 '()
    )
  )
  (if (>= (length pts) 1)
    (setq n2 (cons pts n2))
  )
  (reverse n2)
)
