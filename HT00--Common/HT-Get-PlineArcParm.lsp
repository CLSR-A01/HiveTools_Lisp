;;功 能：取多段线中弧段的参数值
;;参 数：弧起点  弧终点 凸度
;;参 数：=======================
;;返 回：((圆心点坐标 半径 圆心角) (弧中点坐标 弦中点坐标 弦长 弓高) (弧起点 弧终点 凸度))
;;返 回：<顺时针时圆心角为负值>
(defun HT-Get-PlineArcParm (startPt endPt bulge / ang arcmidPt bj bxc cenPt gg r xc xmidPt)
  (setq
    ang    (angle        startPt endPt)      ;弦的角度
    ;bj    (* (atan (abs bulge)) 4)          ;圆心角 如果先取绝对值不利于求弧段中点坐标
    bj     (* (atan      bulge) 4)           ;弧段所对的圆心角度
    xc     (distance     startPt endPt)      ;弦长
    xmidPt (HT-Get-Midpoint startPt endPt)   ;弦中点坐标
    bxc    (* 0.5   xc)                      ;半弦长
    gg     (* bulge bxc)                     ;弓高
  )
  (if (/= 0.0 gg)
    (progn
      ;;由于凸度可能为负，所以半径输出时取绝对值
      (setq r (/ (+ (* bxc bxc) (* gg gg)) (* 2 gg)))          ;导用此公式求出半径 R=(H^2+1/4*I^2)/2H
      (setq cenPt (polar xmidPt (+ ang (/ pi 2)) (- r gg)))    ;圆心坐标
      (setq arcmidPt (polar xmidPt (- ang (/ pi 2)) gg))       ;弧段中点坐标
      (list (list cenPt (abs r) bj) (list arcmidPt xmidPt xc (abs gg)) (list startPt endPt bulge))
    )
    (list (list startPt 0.0 bj) (list nil nil nil nil) (list startPt endPt bulge))
  );if
)

;;设弓形弦AB=I,弓形高为H,设弓形的半径为R,过圆心做拱形弦AB的垂线, 弓高可以通过凸度值与弦长计算得到。
;;弓形弧与C交AB于D，则由垂径定理，AD=1/2AB=1/2I,OD=R-H,
;;在Rt△AOD中由勾股定理得R^2=(R-H)^2+1/4*I^2，所以R=(H^2+1/4*I^2)/2H = (4H^2+2I)/8H。
;;公式推导：R^2=(R-H)^2+1/4I^2  ==> R^2=R^2-2RH+H^2+1/4I^2  ==> 2RH=H^2+1/4I^2 ==> R=(H^2+1/4I^2)/2H

