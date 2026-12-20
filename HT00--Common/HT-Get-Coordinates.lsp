;;功 能：取网格面(Mesh)或实体的顶点列表
;;参 数：图元名 或 obj
;;返 回: 顶点嵌套列表
(defun HT-Get-Coordinates (ename / obj ptn lst n)
  (setq obj (cond
              ((= (type ename) 'ENAME) (vlax-ename->vla-object ename))
              ((= (type ename) 'VLA-OBJECT) ename)
            );cond
  )
  (setq
    ptn (vla-get-Coordinates obj)
    lst '("AcDbPolygonMesh" "AcDbPolyFaceMesh" "AcDb3DPoly" "AcDbLeader" "AcDbPoint" "AcDbSolid" "AcDbTrace" "AcDb2dPolyline" "AcDb3dPolyline")
    n   (if (member (vla-get-objectname obj) lst)
          3
          2
        )
  )
  (HT-List-Div (HT-Get-VariantToList ptn) n)
)