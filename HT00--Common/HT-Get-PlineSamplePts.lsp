;;获取轻量多段线的采样点
(defun HT-Get-PlineSamplePts (ename / atdist closed curpt divdist divnum endparm getpt_atdist i len1 len2 len3 obj pt_lst)
  (setq obj (cond
              ((= (type ename) 'ENAME) (vlax-ename->vla-object ename))
              ((= (type ename) 'VLA-OBJECT) ename)
            );cond
  )

  (if obj
    (progn
      (setq
        i 0
        closed (vlax-curve-isClosed obj)
        endParm (vlax-curve-getEndParam obj)
        Pt_lst '()
      )
      (while (< i endParm)
        (setq
          curPt (vlax-curve-getPointAtParam obj i)
          Pt_lst (cons curPt Pt_lst)
        )
        (if (/= 0 (vla-GetBulge obj i))
          (progn
            (setq
              len1 (vlax-curve-getDistAtParam  obj i)
              len2 (vlax-curve-getDistAtParam obj (1+ i))
              len3 (- len2 len1)
              ;divNum (+ 2 (fix (/ len3 20)))  ;长度除以2后取整，再加2，确定至少分2段
            )
            (cond
              ((<= len3 1) (setq divnum 10))
              ((<= len3 10) (setq divnum 10))
              ((<= len3 100) (setq divnum 15))
              ((<= len3 1000) (setq divnum 50))
              ((<= len3 10000) (setq divnum 200))
              ((<= len3 100000) (setq divnum 1000))
              ((<= len3 1000000) (setq divnum 2000))
              ((<= len3 10000000) (setq divnum 10000))
              (T (setq divnum 10000))
            )
            (setq divDist (/ len3 divNum)) ;取得每小段距离
            (setq atDist len1)
            (repeat (1- divNum)
              (setq atDist (+ atDist divDist))
              (setq getPt_atdist (vlax-curve-getPointatDist obj atDist))
              (setq Pt_lst (cons getPt_atdist Pt_lst))
            )
          )
        )
        (setq i (1+ i))
      )
      (reverse Pt_lst)
    )
  )
);defun_end