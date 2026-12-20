;;旋转视图
(defun HT-QT-VIEW-GV (/ pt1 pt2)
  (setvar "CMDECHO" 0)
  (setq pt1 (getpoint "指定UCS的原点:")
    pt2 (getpoint pt1 "指定X轴上的点:")
  )
  (if (< (setq htg_os (getvar "OSMODE")) 16384)
    (setvar "OSMODE" (+ htg_os 16384))
  );if
  (command "_.UCS" "_Z" pt1 pt2)
  (command "_.PLAN" "")
  (setvar "OSMODE" htg_os)
  (setvar "CMDECHO" 1)
  (princ)
);defun_end