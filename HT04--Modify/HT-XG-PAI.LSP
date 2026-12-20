(defun HT-XG-PAI (/ crz elist ename etype i numchg numno0 numnot oldcmd olderr ss1 ss1len ssno0 vrt yorn)
  ;;Error handler
  (setq olderr *error*)
  (defun *error* (msg)
    (if  (= msg "quit / exit abort")
      (princ)
      (princ (strcat "error: " msg))
    )
    (setq *error* olderr)
    (command "._UCS" "_Restore"  "$FLATTEN-TEMP$" "._UCS" "_Delete" "$FLATTEN-TEMP$")
    (command "._UNDO" "_End")
    (setvar "CMDECHO" oldcmd)
    (princ)
  )

  ;;Function to change Z coordinate to 0
  (defun HT-ZeroZ (key zelist / oplist nplist)
    (setq oplist (assoc key zelist)
      nplist (reverse (append '(0.0) (cdr (reverse oplist))))
      zelist (subst nplist oplist zelist)
    )
    (entmod zelist)
  )

  ;;Setup
  (setq oldcmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "._UNDO" "_Group")
  (command "._UCS"     "_Delete"     "$FLATTEN-TEMP$"
    "._UCS"     "_Save"     "$FLATTEN-TEMP$"
    "._UCS"     "World"
  )        ;set World UCS

  ;;Get input
  (prompt
    (strcat
      "\n此程序校正二维图形的Z坐标不为0的情况."
    )
  )

  (initget "Yes No")
  (setq yorn (getkword "\n是否继续<Y>: "))
  (cond
    ((/= yorn "No")
      (graphscr)
      (prompt "\n选择要拍平的物体: ")
      (prompt
        "<直接回车将会自动选择所有物体>"
      )
      (setq ss1 (ssget))
      (if (null ss1)      ;if enter...
        (princ "\n未选择对象")    ;select all entities in database
        (progn
          ;;*initialize variables
          (setq ss1len (sslength ss1)  ;length of selection set
            i    0      ;loop counter
            numchg 0      ;number changed counter
            numnot 0      ;number not changed counter
            numno0 0      ;number not changed and Z /= 0 counter
            ssno0  (ssadd)    ;selection set of unchanged entities
          )          ;setq

          ;; 首先设置所有Thickness为0; By邱枫
          (princ "\n设置Thickness为0...")
          (command "_.chprop" ss1 "" "_Thickness" 0 "")

          ;;*do the work
          (prompt "\n处理Z轴坐标中...")
          (while (< i ss1len)    ;while more members in the SS
            (if (= 0 (rem i 10))
              (princ (strcat "\r处理Z轴坐标中..." (itoa i)))
            )
            (setq ename (ssname ss1 i)  ;entity name
              elist (entget ename)  ;entity data list
              etype (cdr (assoc 0 elist)) ;entity type
            )

            ;;*Keep track of entities not flattened
            (if (not  (member  etype
                        '("3DFACE"     "ARC"      "ATTDEF"
                           "CIRCLE"     "DIMENSION"  "ELLIPSE"
                           "HATCH"      "INSERT"      "LINE"
                           "LWPOLYLINE" "MTEXT"      "POINT"
                           "POLYLINE"   "SOLID"      "TEXT"
                         )
                      )
                )
              (progn        ;leave others alone
                (setq numnot (1+ numnot))
                (if (/= 0.0 (car (reverse (assoc 10 elist))))
                  (progn      ;add it to special list if Z /= 0
                    (setq numno0 (1+ numno0))
                    (ssadd ename ssno0)
                  )
                )
              )
            )

            ;;Change group 10 Z coordinate to 0 for listed entity types.
            (if (member etype
                  '("3DFACE"   "ARC"       "ATTDEF"   "CIRCLE"
                     "DIMENSION" "ELLIPSE"   "HATCH"   "INSERT"
                     "LINE"   "MTEXT"     "POINT"   "POLYLINE"
                     "SOLID"   "TEXT"
                   )
                )
              (setq elist  (HT-ZeroZ 10 elist)  ;change entities in list above
                numchg (1+ numchg)
              )
            )

            ;;Change group 11 Z coordinate to 0 for listed entity types.
            (if
              (member etype
                '("3DFACE" "ATTDEF" "DIMENSION" "LINE" "TEXT" "SOLID")
              )
              (setq elist (HT-ZeroZ 11 elist))
            )

            ;;Change groups 12 and 13 Z coordinate to 0 for SOLIDs and 3DFACEs.
            (if (member etype '("3DFACE" "SOLID"))
              (progn
                (setq elist (HT-ZeroZ 12 elist))
                (setq elist (HT-ZeroZ 13 elist))
              )
            )

            ;;Change groups 13, 14, 15, and 16
            ;;Z coordinate to 0 for DIMENSIONs.
            (if (member etype '("DIMENSION"))
              (progn
                (setq elist (HT-ZeroZ 13 elist))
                (setq elist (HT-ZeroZ 14 elist))
                (setq elist (HT-ZeroZ 15 elist))
                (setq elist (HT-ZeroZ 16 elist))
              )
            )

            ;;Change each polyline vertex Z coordinate to 0.
            ;;Code provided by Vladimir Livshiz, 09-Oct-1998
            (if (= etype "POLYLINE")
              (progn
                (setq vrt ename)
                (while (not (equal (cdr (assoc 0 (entget vrt))) "SEQEND"))
                  (setq elist (entget (entnext vrt)))
                  (setq crz (cadddr (assoc 10 elist)))
                  (if (/= crz 0)
                    (progn
                      (HT-ZeroZ 10 elist)
                      (entupd ename)
                    )
                  )
                  (setq vrt (cdr (assoc -1 elist)))
                )
              )
            )

            ;;Special handling for LWPOLYLINEs
            (if (member etype '("LWPOLYLINE"))
              (progn
                (setq elist  (subst (cons 38 0.0) (assoc 38 elist) elist)
                  numchg  (1+ numchg)
                )
                (entmod elist)
              )
            )
            (setq i (1+ i))      ;next entity
          )
          (prompt " 完成.")

          ;;Print results
          (prompt (strcat "\n" (itoa numchg) " 个物体已拍平."))
          (prompt
            (strcat "\n" (itoa numnot) " 个物体没有拍平.")
          )

          ;;If there any entities in ssno0, show them
          (if (/= 0 numno0)
            (progn
              (prompt (strcat "  ["
                        (itoa numno0)
                        " 个物体具有非0基点无法处理]"
                      )
              )
              (getstring
                "\n回车可以亮显这些物体... "
              )
              (command "._SELECT" ssno0)
              (getstring "\n请按回车取消亮显... ")
              (command "")
            )
          )
        )
      )

      (command "._UCS" "_Restore"  "$FLATTEN-TEMP$" "._UCS" "_Delete" "$FLATTEN-TEMP$")
      (command "._UNDO" "_End")
      (setvar "CMDECHO" oldcmd)
      (setq *error* olderr)
      (princ)
    )
  )
  (prompt
    "\n二维图形校正程序已加载."
  )
  (princ)
);end_defun
