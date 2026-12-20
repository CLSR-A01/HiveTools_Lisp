;;实体布尔差集
(defun HT-SolidBoolen-Sub (obj1 obj2)
  (vla-Boolean obj1 acSubtraction obj2)
)