(defun HT-QT-PL-TJ (/ en htg_tj_sc i len lst_len ss tj_sc)
  (princ "--统计线段长度")
  (if  (setq ss (ssget  '((0 . "LINE,ARC,CIRCLE,ELLIPSE,*POLYLINE,SPLINE"))
               )
      )
    (progn
      ;;
      (setq lst_len '()
        i 0
      )
      ;;逐个统计
      (repeat (sslength ss)
        (setq
          en (ssname ss i)
          len (vlax-curve-getdistatparam en (vlax-curve-getendparam en))
          lst_len (cons len lst_len)
          i        (1+ i)
        )
      )
      ;;显示输出
      (princ "选择线段的总数：")(princ (sslength ss))
      (princ "  单条线段的长度：") (princ lst_len)
      (setq htg_tj_sc (read (HT-Regedit-ReadVar "tj_sc")))
      (if (null htg_tj_sc)
        (setq htg_tj_sc 1)
      )
      (princ "\n比例缩放--<")(princ htg_tj_sc)(princ ">:")
      (initget 4)
      (setq tj_sc (getdist))
      (if (= tj_sc nil)
        (setq tj_sc htg_tj_sc)
        (setq htg_tj_sc tj_sc)
      ) ;if
      (HT-Regedit-WriteVar (list (list "tj_sc" (vl-princ-to-string htg_tj_sc))))
      (princ "\n所有线段的总长：")(princ (* (apply '+ lst_len) tj_sc))(princ "mm")

    );progn
  )
  (princ)
)
