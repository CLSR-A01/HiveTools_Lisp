;;等分阵列
(defun HT-CJ-DFZL (/ a htg_ar_ms htg_ar_num disx disy flag last_ename ms num pt1 pt2 pt3 pts ss xn xx yn yy)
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

  (setq last_ename (entlast))
  (princ "\n--等分阵列")
  (setq ss (ssget))
  (if ss
    (progn
      (progn
        (setq htg_ar_ms (HT-Regedit-ReadVar "ar_ms"))
        (setq htg_ar_num (read (HT-Regedit-ReadVar "ar_num")))
        (if (= htg_ar_ms nil)
          (setq htg_ar_ms "J")
        )
        (princ "\n--输入总距模式[边界J][中心X]<")(princ htg_ar_ms)(princ ">:")  ;;显示默认值
        (initget 6 "J X")
        (setq ms (getkword))
        (if (null ms)
          (setq ms htg_ar_ms)
          (setq htg_ar_ms ms)
        )
      ) ;progn
      (initget 1)
      (setq pt1 (getpoint "\n指定基点:"))
      (initget 1)
      (setq pt2 (getpoint pt1))
      (if (< (setq htg_os (getvar "osmode")) 16384)
        (setvar "osmode" (+ htg_os 16384))
      )
      (if (and pt1 pt2)
        nil
        (quit)
      )
      (progn
        (if (= htg_ar_num nil)
          (setq htg_ar_num 2)
        )
        (princ "\n输入等分数量<")(princ htg_ar_num)(princ ">:")  ;;显示默认值
        (initget 6)
        (setq num (getint))
        (if (null num)
          (setq num htg_ar_num)
          (setq htg_ar_num num)
        )
        (HT-Regedit-WriteVar (list (list "ar_ms" htg_ar_ms)))
        (HT-Regedit-WriteVar (list (list "ar_num" (vl-princ-to-string htg_ar_num))))
      ) ;progn
      (if num
        nil
        (quit)
      )
      (setq pt3 pt1)
      (setq xx (/ (- (car pt2)(car pt1)) num))
      (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
      (if (= ms "J")
        (progn
          (setq pts (HT-Get-9pt-SS ss '(1 3 7)))
          (setq disx (distance (car pts) (cadr pts)))
          (setq disy (distance (car pts) (caddr pts)))

          (setq xn (- (car pt1) (car pt2)))
          (setq yn (- (cadr pt1)(cadr pt2)))
          (cond
            ;竖向正交等分
            ((equal xn 0 0.001)
              (if (>= (cadr pt2) (cadr pt1))
                (progn
                  (setq pt2 (list (car pt2)(- (cadr pt2) disy)))
                  (setq xx 0)
                  (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
                )
                (progn
                  (setq pt2 (list (car pt2)(+ (cadr pt2) disy)))
                  (setq xx 0)
                  (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
                )
              );if
            )
            ;横向正交等分
            ((equal yn 0 0.001)
              (if (>= (car pt2) (car pt1))
                (progn
                  (setq pt2 (list (- (car pt2) disx) (cadr pt2)))
                  (setq xx (/ (- (car pt2)(car pt1)) num))
                  (setq yy 0)
                )
                (progn
                  (setq pt2 (list (+ (car pt2) disx) (cadr pt2)))
                  (setq xx (/ (- (car pt2)(car pt1)) num))
                  (setq yy 0)
                )
              );if
            )
            ;非正交等分
            (t
              (cond
                ((and (> (car pt2) (car pt1)) (> (cadr pt2) (cadr pt1)))
                  (progn
                    (setq pt2 (list (- (car pt2) disx)(cadr pt2)))
                    (setq xx (/ (- (car pt2)(car pt1)) num))
                    (setq pt2 (list (car pt2)(- (cadr pt2) disy)))
                    (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
                  )
                )
                ((and (< (car pt2) (car pt1)) (> (cadr pt2) (cadr pt1)))
                  (progn
                    (setq pt2 (list (+ (car pt2) disx)(cadr pt2)))
                    (setq xx (/ (- (car pt2)(car pt1)) num))
                    (setq pt2 (list (car pt2)(- (cadr pt2) disy)))
                    (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
                  )
                )
                ((and (< (car pt2) (car pt1)) (< (cadr pt2) (cadr pt1)))
                  (progn
                    (setq pt2 (list (+ (car pt2) disx)(cadr pt2)))
                    (setq xx (/ (- (car pt2)(car pt1)) num))
                    (setq pt2 (list (car pt2)(+ (cadr pt2) disy)))
                    (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
                  )
                )
                ((and (> (car pt2) (car pt1)) (< (cadr pt2) (cadr pt1)))
                  (progn
                    (setq pt2 (list (- (car pt2) disx)(cadr pt2)))
                    (setq xx (/ (- (car pt2)(car pt1)) num))
                    (setq pt2 (list (car pt2)(+ (cadr pt2) disy)))
                    (setq yy (/ (- (cadr pt2) (cadr pt1)) num))
                  )
                )
              )
            )
          );cond
        )
      );if
      (if (= ms "J")
        (setq num (1+ num))
      )
      (repeat (1- num)
        (setq pt3 (list (+ (car pt3) xx) (+ (cadr pt3) yy)))
        (command "_.copy" ss "" "none" pt1  "none" pt3)
      );repeat
    );progn
    (prompt "未选择对象！")
  ) ;if

  (HT-Highlight-EnameList (HT-Get-EntAfterObjects last_ename) htg_doc)
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
)
