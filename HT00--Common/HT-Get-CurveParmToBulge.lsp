;;功  能: 根据给定信息计算多段线下的凸度 (圆心角为顺时针时输入负值)
;;参  数: 圆心点坐标/圆心角度/圆弧的图元名  起点坐标  终点坐标  时钟方向(T为逆时针 nil为顺时针)
;;参  数: =======================================================================================
;;返  回: ((弧起点 弧终点 凸度) (圆心点坐标 半径 圆心角) (弧中点坐标 弦中点坐标 弦长 弓高))  
;;示  例：(HT-Get-CurveParmToBulge center-pt start-pt end-pt t/nil)
;;示  例：(HT-Get-CurveParmToBulge 0.88/-0.88 start-pt end-pt t/nil)
;;示  例：(HT-Get-CurveParmToBulge arc-ename nil nil nil/t)
(defun HT-Get-CurveParmToBulge (centerpt startpt endpt clockwise / ang arcmidpt bj bulge bxc cj endang gg pts r startang v1 v2 xc xmidpt)
	(cond	
		;;如果是圆弧的图元名，提取现成dxf信息计算圆心包角
		((= (type centerpt) 'ENAME)
			(setq pts (HT-Get-EntDxf centerpt '(10 40 50 51)))
			(setq
				centerpt (car pts)
				r        (cadr pts)
				startang (nth 2 pts)
				endang   (nth 3 pts)
			)
			(setq
				startpt (polar centerpt startang r)
				endpt   (polar centerpt endang r)	
			)
			(if (> endang startang)
				(setq bj (- endang startang))
				(setq bj (+ (- endang startang) (* 2 pi))) 		
			)
		)
		;;如果给了圆心角度，则直接赋值
		((not (listp centerpt))
			(setq bj centerpt)
			;;如果包角为负值先转成逆时针的包角
			(if (< bj 0)	
				(setq bj (+ bj (* 2 pi)))			
			)	
		)
		(T nil)
	)
	(if bj
		nil
		(progn
			(setq startang (angle centerpt startpt))
			(setq endang   (angle centerpt endpt))
			(if (> endang startang)
				(setq bj (- endang startang))
				(setq bj (+ (- endang startang) (* 2 pi))) 		
			)
		)	
	)
	;;前面计算所有bj全为逆时针角度
	;如果需要顺时针凸度则要减2pi
	(if clockwise
		(setq bulge (HT-Math-Tan (* bj 0.25)))
		(setq bulge (HT-Math-Tan (* (- bj (* 2 pi)) 0.25)))	
	)
	;;计算其它参数值
	(progn
		(setq ang (angle startpt endpt)) ;弦的角度
		(setq
			xc     (distance startpt endpt)         ;弦长
			xmidpt (HT-Get-Midpoint startpt endpt)  ;弦中点坐标
			bxc    (* 0.5 xc)                       ;半弦长
			gg     (* bulge bxc)                    ;弓高
		);setq
		(if (/= 0.0 gg)
			(progn
				;;由于凸度可能为负，所以半径输出时取绝对值
				(if r
					nil
					(setq r (/ (+ (* bxc bxc) (* gg gg)) (* 2 gg))) ;导用此公式求出半径 R=(H^2+1/4*I^2)/2H 
				)
				(if (listp centerpt)
					nil
					(setq centerpt (polar xmidpt (+ ang (/ pi 2)) (- r gg)))  ;;圆心坐标			
				)
				(setq arcmidpt (polar xmidpt (- ang (/ pi 2)) gg))          ;;弧段中点坐标		
			)		
		);if					
	);progn	
	(list (list startpt endpt bulge) (list (if r centerpt nil) (if r (abs r) 0.0) bj) (list arcmidpt xmidpt xc (abs gg)))
)
