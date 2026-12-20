;;功 能：建立多段线 (输入参数都不要带组码)
;;参 数：点表---凸度表---闭合T/nil---扩展数据/nil---图层字符串/nil
;;参 数：---------------------------------------------------------
;;参 数：扩展数据同样不要带-3组码，以应用app开头的嵌套表
;;参 数：("HiveTools_Lisp" (1002 . "{")(1000 . "index") (1070 . 1) (1042 . 100) (1002 . "}"))
;;返 回：新建对象的图元名 否则返回nil
(defun HT-Make-Lwpolyline (pts tudu closed xdata lay / ent i ptn pts_new pt_count)
  (setq pt_count (length pts))
  (if pts
    (progn
      ;;如果凸度不为空且长度与点表相等，则合并
      (if (and (/= tudu nil)(= pt_count (length tudu)))
        (progn
          (setq
            i 0
            pts_new '()
          )
          (repeat pt_count
            (setq
              ptn (list (cons 10 (nth i pts)) (cons 42 (nth i tudu)))
              pts_new (append pts_new ptn)
              i (1+ i)
            );setq
          );repeat
        );progn
        (setq pts_new (mapcar '(lambda (x) (cons 10 x)) pts))
      )
      (if lay
        (setq lay (cons 8 lay))
      )
      (if xdata
        (progn
          (setq xdata   (list -3 xdata))
          (setq pts_new (append pts_new (list xdata)))
        )
      )
      (setq ent
        (append
          (vl-remove-if 'null
            (list
              '(0 . "LWPOLYLINE")
              '(100 . "AcDbEntity")
              '(100 . "AcDbPolyline")
              lay
              (cons 90 pt_count)
              (cons 70 (if closed 1 0))
            );list
          ) ;vl-remove-if
          pts_new
        )
      )  ;setq
      (if (entmake ent)
        (entlast)
        nil
      )
    );progn
    nil
  );if
)


