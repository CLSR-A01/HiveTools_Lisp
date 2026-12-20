;;切割框专用闭合检查<排除非多段线>
(defun HT-XG-BHJC (/ i lst lstnew new_ss s ss)
  (setvar "CMDECHO" 0)
  ;;选择对象
  (setq ss (ssget)
    i 0
    new_ss (ssadd)
  )
  (if ss
    (progn
      ;;筛选多段线对象
      (setq lst (HT-SS->List ss))
      (setq lstnew (vl-remove-if-not
                     '(lambda (x / y)(setq y (cdr (assoc 0 (entget x))))(= y "LWPOLYLINE"))
                     lst)
      );setq
      (if (= (length lst) (length lstnew))
        nil
        (princ "\n选中对象中<< 存在非多段线 >>对象，请注意核查转换！")
      )
      (setq ss (HT-List->SS lstnew))
      (while (setq s (ssname ss i))
        (if (= (HT-Get-EntDxf s 70) 0)
          (ssadd s new_ss)
        )
        (setq i (1+ i))
      )
      (if (= (sslength new_ss) 0)
        (princ "\n选择集中--没有--非闭合对象！")
        (princ "\n--已亮显--非闭合对象！")
      )
    )
    (princ "\n未选择对象！")
  )
  (sssetfirst nil new_ss)
  (setvar "CMDECHO" 1)
  (princ)
) ;defun_end

