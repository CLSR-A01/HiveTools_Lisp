;只显专用图层
(defun HT-LayOnlyShowHT (/ clayer i lay lay_lst len)
  (setvar "cmdecho" 0)
  (command "_.undo" "be")
  (princ "\n--只显示专用图层")
  (setq htg_layerList (read (HT-Regedit-ReadVar "laylst_ht")))
  (if htg_layerList
    nil
    (setq htg_layerList '("ZMR_001" "ZMR_002" "ZMR_003" "ZMR_004" "ZMR_005" "ZMR_006" "ZMR_007"
                          "ZMR_008" "ZMR_009" "ZMR_010" "ZMR_011" "ZMR_012" "ZMR_013" "ZMR_101辅助线"
                          "ZMR_102分缝" "ZMR_103分格线" "ZMR_104编号" "ZMR_105卡纸" "ZMR_106压条"
                          "ZMR_107瓦面" "ZMR_108飘窗" "ZMR_109辅助看线" "ZMR_110栏杆" "ZMR_111柱子或横梁"
                          "ZMR_112标注" "ZMR_113底图" "ZMR_114审核意见" "ZMR_115修剪区域" "ZMR_116院墙"
                          "ZMR_117台阶或连廊" "ZMR_118核芯筒" "ZMR_119切开线" "ZMR_201造型断面"
                          "ZMR_202精雕范围" "ZMR_203临时料位轮廓线" "ZMR_204曲面雕刻线" "ZMR_205锥刀勾线"
                          "ZMR_206投影勾线" "ZMR_301区域雕刻0.5" "ZMR_302区域雕刻1.0" "ZMR_303区域雕刻1.5"
                          "ZMR_304区域雕刻2.0" "ZMR_305区域雕刻2.5" "ZMR_306区域雕刻3.0" "ZMR_307区域雕刻3.5"
                          "ZMR_308区域雕刻4.0" "ZMR_309区域雕刻4.5" "ZMR_401勾线0.6" "ZMR_402勾线1.1"
                          "ZMR_403勾线1.6" "ZMR_404勾线2.1" "ZMR_405勾线2.6" "ZMR_406勾线3.1"
                          "ZMR_407勾线3.6" "ZMR_408勾线4.1" "ZMR_409勾线4.6"
                        )
    )
  )
  (setq len (length htg_layerList))
  (setq clayer (getvar "clayer"))
  (setq i 0
    lay_lst (HT-Get-LayerList "layer")
  )
  (while (< i len)
    (setq lay_lst (vl-remove (nth i htg_layerList) lay_lst))
    (setq i (1+ i))
  )
  (setq i 0)
  (repeat (length lay_lst)
    (setq lay (nth i lay_lst))
    (setq lay (vl-string-subst "`#" "#" lay))
    (setq lay (vl-string-subst "`@" "@" lay))
    (if (= lay clayer)
      (command "_.layer" "off" lay "y" "")
      (command "_.layer" "off" lay "")
    )
    (setq i (1+ i))
  )
  (princ "\n非专用图层均已关闭。")
  (command "_.undo" "e")
  (setvar "cmdecho" 1)
  (princ)
)


