(defun HT-XG-SS-MOV (/ jp jz mode movdc movDis ss htg_ss_movdis)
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

  (princ "--选择集正交移动")
  (progn
    (setq htg_ss_movDis (read (HT-Regedit-ReadVar "ss_movdis")))
    (if (= htg_ss_movDis nil)
      (setq htg_ss_movDis 10))
    (princ "\n输入移动步距<")(princ htg_ss_movDis)(princ ">:")  ;;显示默认值
    (initget 6)
    (setq movDis (getreal))
    (if (= movDis nil)
      (setq movDis htg_ss_movDis)
      (setq htg_ss_movDis movDis)
    )
    (HT-Regedit-WriteVar (list (list "ss_movdis" (vl-princ-to-string htg_ss_movDis))))
  ) ;progn
  (setq mode t)
  (setq ss (ssget))
  (if ss
    (progn
      (princ "\n[向左移动L/向右移动R/向上移动T/向下移动D]--空格键退出")
      (while mode
        (setq movdc (grread nil 6 1)
          jp (car movdc)
          jz (cadr movdc)
        )
        ;(princ movdc)
        (if (and (= jp 2) (= jz 32))
          (setq mode nil)
        ) ;空格键退出(2 32)
        (if mode
          (cond
            ((and (= jp 2) (= jz 108))
              (command "_.move" ss "" "" (list (- htg_ss_movDis) 0 0))
            );cond_1 向左移动
            ((and (= jp 2) (= jz 114))
              (command "_.move" ss "" "" (list htg_ss_movDis 0 0))
            );cond_1 向右移动
            ((and (= jp 2) (= jz 116))
              (command "_.move" ss "" "" (list 0 htg_ss_movDis 0))
            );cond_1 向上移动
            ((and (= jp 2) (= jz 100))
              (command "_.move" ss "" "" (list 0 (- htg_ss_movDis) 0))
            ) ;cond_1 向下移动
            (t (setq mode t))
          ) ;cond_end
        );if
      ) ;while
    );progn
  );if
  (setq *error* htg-*error*-bak)
  (setvar "osmode" htg_os)
  (vla-endundomark htg_doc)
  (setvar "nomutt" 0)
  (setvar "cmdecho" 1)
  (princ)
);defun_end