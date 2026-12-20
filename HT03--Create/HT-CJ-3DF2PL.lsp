;取3DFACE三个顶点重建多段线
(defun HT-CJ-3DF2PL (/ en ent i lst pt1 pt2 pt3 ss)
  (setq ss (ssget '((0 . "3DFACE"))))
  (if ss
    (progn
      (setq i 0)
      (setq lst (ssadd))
      (while (setq en (ssname ss i))
        (setq ent (entget en))
        (setq pt1 (cdr (assoc 10 ent)))
        (setq pt2 (cdr (assoc 11 ent)))
        (setq pt3 (cdr (assoc 12 ent)))
        (entmake
          (list '(0 . "LWPOLYLINE")
            '(100 . "AcDbEntity")
            '(100 . "AcDbPolyline")
            '(90 . 3)
            '(70 . 1)
            (cons 10 pt1)
            (cons 10 pt2)
            (cons 10 pt3)
          )
        );entmake
        (ssadd (entlast) lst)
        (setq i (1+ i))
      );while
    );progn
    (prompt "未选择3DFACE对象!")
  );if
  (sssetfirst nil lst)
  (princ)
)