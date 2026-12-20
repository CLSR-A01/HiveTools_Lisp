;顺序递增编号
(defun HT-QT-TXT-DZBH (/ h1 hz ms n1 nhz nqz oce1 p1 qz sxh1 txt htg_txt_bh1 htg_txt_h1 zn)
  (vl-load-com)
  (setq oce1 (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (setq ms (vla-get-modelspace
             (vla-get-activedocument (vlax-get-acad-object))
           )
  )
  (if qz
    ()
    (setq qz "")
  )
  (if hz
    ()
    (setq hz "")
  )
  (initget "c")
  (setq nqz (getstring (strcat "\n请输入前缀<" qz ">/c(为空): " )))
  (cond
    ((= nqz "c") (setq qz ""))
    (T (if (/= nqz "")(setq qz nqz)))
  )
  (setq nhz (getstring (strcat "\n请输入后缀<" hz ">/c(为空): " )))
  (cond
    ((= nhz "c") (setq hz ""))
    (T (if (/= nhz "")(setq hz nhz)))
  )
  (setq htg_txt_bh1 (read (HT-Regedit-ReadVar "txt_bh1")))
  (setq htg_txt_h1 (read (HT-Regedit-ReadVar "txt_h1")))

  (if (= htg_txt_bh1 nil)
    (setq htg_txt_bh1 1)
  )
  (princ "\n请输入起始序号 <")(princ htg_txt_bh1)(princ ">:")
  (if (not (setq n1 (getint)))
    (setq n1 htg_txt_bh1)
    (setq htg_txt_bh1 n1)
  )

  (if (not (setq zn (getint "\n请输入增加或减少的序数 <+1>: ")))
    (setq zn 1)
  )
  (if (= htg_txt_h1 nil)
    (setq htg_txt_h1 600)
  )
  (princ "\n请指定文字高度 <")(princ htg_txt_h1)(princ ">:")
  (if (not (setq h1 (getreal)))
    (setq h1 htg_txt_h1)
    (setq htg_txt_h1 h1)
  )
  (HT-Regedit-WriteVar (list (list "txt_bh1" (vl-princ-to-string htg_txt_bh1))))
  (HT-Regedit-WriteVar (list (list "txt_h1" (vl-princ-to-string htg_txt_h1))))

  (setq sxh1 (strcat qz (itoa n1) hz))
  (setq p1 (getpoint "\n请指定插入点: "))
  (while (/= p1 nil)
    (setq p1 (vlax-3d-point p1))
    (setq txt  (vla-addtext
                 ms
                 sxh1
                 p1
                 h1
               )
    )

    (setq
      n1   (+ n1 zn)
      sxh1 (strcat qz (itoa n1) hz)
      p1   (getpoint "\n请指定下一插入点: ")
    )

  )
  (setvar "CMDECHO" oce1)
  (vlax-release-object ms)
  (princ)
)
