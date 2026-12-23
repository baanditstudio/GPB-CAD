;;; ==========================================================================
;;; ArchSuite 2024 - Architectural Block Library & Dynamic Suite for Mac
;;; Single Self-Contained Master File (100% Native Mac AutoLISP)
;;; Features:
;;; 1. Fast Native File Dialog with Vector Preview (1-9, VD, VW, VC, VF, VT, VP, VTR, VV, VAN)
;;; 2. Floating Clickable Button Toolbar (AS / ABAR / AMENU) with 10 Categories
;;; 3. Foolproof Block Exporter (SAVELIB) supporting all 10 categories
;;; File: ArchSuite.lsp
;;; ==========================================================================

;; Global Library Directory (Dynamic Path Resolution for Mac/Windows via Google Drive)
(defun arch:get-root-path (/ p candidates check-path homePath dwgPfx)
  (defun check-path (dir)
    (if (and dir
             (= (type dir) 'STR)
             (/= dir "")
             (vl-file-directory-p dir)
             (or (findfile (strcat dir "/ArchSuite-GPBCAD.lsp"))
                 (findfile (strcat dir "/ArchSuite.lsp"))
                 (vl-file-directory-p (strcat dir "/Library"))))
      dir
      nil
    )
  )
  (setq homePath
    (cond
      ((and (getenv "HOME") (/= (getenv "HOME") ""))
       (getenv "HOME"))
      ((findfile "~"))
      (t "/Users/bunditbinsuk")
    )
  )
  (setq dwgPfx (getvar "DWGPREFIX"))
  (if (or (not dwgPfx) (/= (type dwgPfx) 'STR)) (setq dwgPfx ""))

  (setq candidates
    (list
      ;; 1. Check if ArchSuite.lsp can be found directly via AutoCAD search paths
      (if (setq p (findfile "ArchSuite-GPBCAD.lsp")) (vl-filename-directory p) nil)
      (if (setq p (findfile "ArchSuite.lsp")) (vl-filename-directory p) nil)
      (if (setq p (findfile "ArchSuite_Toolbar.dcl")) (vl-filename-directory p) nil)
      ;; 2. Google Drive CloudStorage path on macOS
      (check-path "/Users/bunditbinsuk/Library/CloudStorage/GoogleDrive-baandit.studio@gmail.com/My Drive/Work_Projects/CAD Support File/AutoLisp")
      (if (and homePath (/= homePath ""))
        (check-path (strcat homePath "/Library/CloudStorage/GoogleDrive-baandit.studio@gmail.com/My Drive/Work_Projects/CAD Support File/AutoLisp"))
      )
      ;; 3. Check current drawing folder
      (if (/= dwgPfx "") (check-path dwgPfx))
      (if (/= dwgPfx "") (check-path (strcat dwgPfx "CAD Support File/AutoLisp")))
    )
  )
  (setq p nil)
  (while (and candidates (not p))
    (if (car candidates) (setq p (car candidates)))
    (setq candidates (cdr candidates))
  )
  (if p p "/Users/bunditbinsuk/Library/CloudStorage/GoogleDrive-baandit.studio@gmail.com/My Drive/Work_Projects/CAD Support File/AutoLisp")
)

(if (not *ARCH_ROOT*)
  (setq *ARCH_ROOT* (arch:get-root-path))
)
(if (not *ARCH_LIB_ROOT*)
  (setq *ARCH_LIB_ROOT* (strcat *ARCH_ROOT* "/Library"))
)

;; Global unit scale variable (1.0 for Meters, 1000.0 for Millimeters)
(if (not *ARCH_UNIT_SCALE*) (setq *ARCH_UNIT_SCALE* 1.0))
(if (not *ARCH_UNIT_NAME*)  (setq *ARCH_UNIT_NAME* "M"))

;; Safe variable set
(vl-catch-all-apply 'setvar (list "THUMBSAVE" 1))

;; Restore AutoCAD Native Commands for 'A' (ARC) and 'M' (MOVE) in active session
(defun c:A () (vl-cmdf "_.arc") (princ))
(defun c:M () (vl-cmdf "_.move") (princ))

;;; ==========================================================================
;;; SECTION 1: CORE UTILITIES & ENVIRONMENT (Pure AutoLISP - 100% Mac Safe)
;;; ==========================================================================

(defun arch:init-env ()
  (setq *arch-old-error* *error*)
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*exit*,*quit*,*function cancelled*")))
      (princ (strcat "\n[ArchSuite Error] " msg))
    )
    (arch:restore-env)
    (princ)
  )
  (setq *arch-old-cmdecho*   (getvar "CMDECHO"))
  (setq *arch-old-osmode*    (getvar "OSMODE"))
  (setq *arch-old-clayer*    (getvar "CLAYER"))
  (setq *arch-old-orthomode* (getvar "ORTHOMODE"))
  (setq *arch-old-cecolor*   (getvar "CECOLOR"))
  (setvar "CMDECHO" 0)
  (princ)
)

(defun arch:restore-env ()
  (if *arch-old-cmdecho*   (setvar "CMDECHO"   *arch-old-cmdecho*))
  (if *arch-old-osmode*    (setvar "OSMODE"    *arch-old-osmode*))
  (if *arch-old-clayer*    (setvar "CLAYER"    *arch-old-clayer*))
  (if *arch-old-orthomode* (setvar "ORTHOMODE" *arch-old-orthomode*))
  (if *arch-old-cecolor*   (setvar "CECOLOR"   *arch-old-cecolor*))
  (if *arch-old-error*     (setq *error* *arch-old-error*))
  (princ)
)

(defun arch:ensure-layer (layerName colorNum linetypeStr)
  (if (not (tblsearch "LAYER" layerName))
    (progn
      (if (and linetypeStr (/= linetypeStr "Continuous"))
        (progn
          (if (not (tblsearch "LTYPE" linetypeStr))
            (vl-cmdf "_.-linetype" "_load" linetypeStr "acad.lin" "")
          )
          (vl-cmdf "_.-layer" "_m" layerName "_c" (itoa colorNum) layerName "_l" linetypeStr layerName "")
        )
        (vl-cmdf "_.-layer" "_m" layerName "_c" (itoa colorNum) layerName "")
      )
    )
  )
  (setvar "CLAYER" layerName)
)

(defun arch:scale (valInMeters)
  (* (float valInMeters) *ARCH_UNIT_SCALE*)
)

;; Unit Switcher
(defun c:ARCH_UNIT (/ opt)
  (arch:init-env)
  (initget "M MM")
  (setq opt (getkword (strcat "\nเลือกหน่วยการทำงาน [Meters/Millimeters] <" *ARCH_UNIT_NAME* ">: ")))
  (if (not opt) (setq opt *ARCH_UNIT_NAME*))
  (if (= (strcase opt) "MM")
    (progn
      (setq *ARCH_UNIT_SCALE* 1000.0)
      (setq *ARCH_UNIT_NAME* "MM")
      (princ "\n[ArchSuite] หน่วยถูกตั้งเป็น: มิลลิเมตร (Millimeters - mm)")
    )
    (progn
      (setq *ARCH_UNIT_SCALE* 1.0)
      (setq *ARCH_UNIT_NAME* "M")
      (princ "\n[ArchSuite] หน่วยถูกตั้งเป็น: เมตร (Meters - m)")
    )
  )
  (arch:restore-env)
  (princ)
)
(defun c:AUNIT () (c:ARCH_UNIT))

;;; ==========================================================================
;;; SECTION 2: CLICKABLE BUTTON TOOLBAR (AS / ABAR / AMENU)
;;; ==========================================================

;; GPB-CAD polyfill: layoutlist (reads ACAD_LAYOUT dictionary when native layoutlist is absent)
(if (not (= (type layoutlist) 'SUBR))
  (defun layoutlist (/ dict out pair)
    (setq dict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
    (setq out nil)
    (foreach pair dict
      (if (and (= (car pair) 3) (/= (strcase (cdr pair)) "MODEL"))
        (setq out (append out (list (cdr pair))))
      )
    )
    out
  )
)

;; GPB-CAD helper: switch Model/Paper space safely (TILEMODE is read-only in GPB-CAD)
(defun arch:set-tilemode (mode layName / lays)
  (vl-catch-all-apply 'setvar (list "TILEMODE" mode))
  (if (/= (getvar "TILEMODE") mode)
    (if (= mode 1)
      (vl-cmdf "_.-layout" "_S" "Model")
      (progn
        (if (and layName (/= layName ""))
          (vl-cmdf "_.-layout" "_S" layName)
          (progn
            (setq lays (layoutlist))
            (if lays (vl-cmdf "_.-layout" "_S" (car lays)))
          )
        )
      )
    )
  )
)

;; GPB-CAD compatibility helper: detect whether DCL dialogs are available
(defun arch:has-dcl ()
  (and (= (type load_dialog) 'SUBR)
       (= (type new_dialog) 'SUBR)
       (= (type start_dialog) 'SUBR))
)

;; GPB-CAD Command-Line Quick Menu (replaces DCL toolbar when DCL is unavailable)
(defun arch:gpb-quick-menu (/ opt)
  (princ "\n================= [ArchSuite for GPB-CAD] =================")
  (princ "\n  [บล็อกอาคาร]  1=ประตู  2=หน้าต่าง  3=เสา  4=เฟอร์นิเจอร์  5=Tag")
  (princ "\n  [แวดล้อม]     6=คน  7=ต้นไม้  8=รถ  9=สัตว์  0=ทั่วไป")
  (princ "\n  [จัดหน้า/เครื่องมือ]  Layout  M2L  TB  VPS  Save  Unit  Fast")
  (princ "\n===========================================================")
  (initget "1 2 3 4 5 6 7 8 9 0 Layout M2L TB VPS Save Unit Fast")
  (setq opt (getkword "\nเลือกคำสั่ง [1/2/3/4/5/6/7/8/9/0/Layout/M2L/TB/VPS/Save/Unit/Fast]: "))
  (cond
    ((= opt "1")      (c:VD))
    ((= opt "2")      (c:VW))
    ((= opt "3")      (c:VC))
    ((= opt "4")      (c:VF))
    ((= opt "5")      (c:VT))
    ((= opt "6")      (c:VP))
    ((= opt "7")      (c:VTR))
    ((= opt "8")      (c:VV))
    ((= opt "9")      (c:VAN))
    ((= opt "0")      (c:0))
    ((= opt "Layout") (c:ALAYOUT))
    ((= opt "M2L")    (c:M2L))
    ((= opt "TB")     (c:ATB))
    ((= opt "VPS")    (c:VPSCALE))
    ((= opt "Save")   (c:SAVELIB))
    ((= opt "Unit")   (c:ARCH_UNIT))
    ((= opt "Fast")   (c:FASTPS))
  )
  (princ)
)

(defun c:ABAR (/ dclFile dclId actionChoice)
  (setq dclFile
    (cond
      ((findfile "ArchSuite_Toolbar.dcl"))
      ((and *ARCH_ROOT* (findfile (strcat *ARCH_ROOT* "/ArchSuite_Toolbar.dcl"))))
      (t nil)
    )
  )
  (setq actionChoice nil)

  (if (and (arch:has-dcl) dclFile (findfile dclFile))
    (progn
      (setq dclId (load_dialog dclFile))
      (if (and dclId (new_dialog "arch_toolbar" dclId))
        (progn
          ;; Column 1: Architecture
          (action_tile "btn_door"     "(setq actionChoice 'VD)(done_dialog 1)")
          (action_tile "btn_win"      "(setq actionChoice 'VW)(done_dialog 1)")
          (action_tile "btn_struct"   "(setq actionChoice 'VC)(done_dialog 1)")
          (action_tile "btn_furn"     "(setq actionChoice 'VF)(done_dialog 1)")
          (action_tile "btn_tag"      "(setq actionChoice 'VT)(done_dialog 1)")

          ;; Column 2: Landscape & Entourage
          (action_tile "btn_people"   "(setq actionChoice 'VP)(done_dialog 1)")
          (action_tile "btn_trees"    "(setq actionChoice 'VTR)(done_dialog 1)")
          (action_tile "btn_vehicles" "(setq actionChoice 'VV)(done_dialog 1)")
          (action_tile "btn_animals"  "(setq actionChoice 'VAN)(done_dialog 1)")
          (action_tile "btn_custom"   "(setq actionChoice 'CUST)(done_dialog 1)")

          ;; Paper Space & Layout Tools
          (action_tile "btn_layout"   "(setq actionChoice 'LAYOUT)(done_dialog 1)")
          (action_tile "btn_m2l"      "(setq actionChoice 'M2L)(done_dialog 1)")
          (action_tile "btn_tb"       "(setq actionChoice 'TB)(done_dialog 1)")
          (action_tile "btn_fastps"   "(setq actionChoice 'FASTPS)(done_dialog 1)")
          (action_tile "btn_vpscale"  "(setq actionChoice 'VPSCALE)(done_dialog 1)")
          (action_tile "btn_cleanps"  "(setq actionChoice 'CLEANPS)(done_dialog 1)")
          (action_tile "btn_fixgrip"  "(setq actionChoice 'FIXGRIP)(done_dialog 1)")

          ;; Management
          (action_tile "btn_save"     "(setq actionChoice 'SAVE)(done_dialog 1)")
          (action_tile "btn_genprev"  "(setq actionChoice 'GENPREV)(done_dialog 1)")
          (action_tile "btn_finder"   "(setq actionChoice 'FINDER)(done_dialog 1)")
          (action_tile "cancel"       "(done_dialog 0)")

          (start_dialog)
          (unload_dialog dclId)

          (cond
            ((= actionChoice 'VD)      (c:VD))
            ((= actionChoice 'VW)      (c:VW))
            ((= actionChoice 'VC)      (c:VC))
            ((= actionChoice 'VF)      (c:VF))
            ((= actionChoice 'VT)      (c:VT))
            ((= actionChoice 'VP)      (c:VP))
            ((= actionChoice 'VTR)     (c:VTR))
            ((= actionChoice 'VV)      (c:VV))
            ((= actionChoice 'VAN)     (c:VAN))
            ((= actionChoice 'CUST)    (c:ACUST))
            ((= actionChoice 'LAYOUT)  (c:ALAYOUT))
            ((= actionChoice 'M2L)     (c:M2L))
            ((= actionChoice 'TB)      (c:ATB))
            ((= actionChoice 'FASTPS)  (c:FASTPS))
            ((= actionChoice 'VPSCALE) (c:VPSCALE))
            ((= actionChoice 'CLEANPS) (c:CLEANPS))
            ((= actionChoice 'FIXGRIP) (c:FIXGRIP))
            ((= actionChoice 'SAVE)    (c:SAVELIB))
            ((= actionChoice 'GENPREV) (c:GENPREV))
            ((= actionChoice 'FINDER)  (c:OPENLIB))
          )
        )
        (progn
          (princ "\n[ArchSuite] ไม่สามารถแสดงหน้าต่างปุ่มกด DCL ได้ สลับมาเปิดเมนูคำสั่ง:")
          (c:ARCHLIB)
        )
      )
    )
    (arch:gpb-quick-menu)
  )
  (princ)
)

;; Primary shortcuts for toolbar / menu:
(defun c:AS () (c:ABAR))
(defun c:AA () (c:ABAR))
(defun c:ARCH () (c:ABAR))
(defun c:AMENU () (c:ABAR))
(defun c:ABTN () (c:ABAR))
(defun c:ATOOLBAR () (c:ABAR))

;;; ==========================================================================
;;; SECTION 3: LOCAL DWG BLOCK LIBRARY ENGINE
;;; ==========================================================================

;; Helper: Multi-Engine Mac Finder Launcher
(defun arch:open-finder (folderPath / url)
  (if (not folderPath) (setq folderPath *ARCH_LIB_ROOT*))
  (if (= (type startapp) 'SUBR)
    (progn
      (vl-catch-all-apply 'startapp (list "/usr/bin/open" folderPath))
      (setq url (strcat "file://" folderPath))
      (vl-catch-all-apply 'vl-cmdf (list "_.browser" url))
      (vl-catch-all-apply 'vl-cmdf (list "_.sh" (strcat "/usr/bin/open \"" folderPath "\"")))
      (princ (strcat "\n[ArchSuite] เปิดโฟลเดอร์ใน Mac Finder เรียบร้อย: " folderPath))
    )
    (princ (strcat "\n[ArchSuite] โฟลเดอร์คลังบล็อก (เปิดจาก Finder): " folderPath))
  )
  (princ)
)

;; Helper: Recursively collect 2D line segments (x1 y1 x2 y2 col) from a block definition
;; 100% Pure AutoLISP — works natively on AutoCAD for Mac & Windows (no MSLIDE/COM needed!)
(defun arch:collect-blk-segs (blkName ox oy sx sy ang depth maxDepth / blkEnt ed etype col
                              ca sa pts p1 p2 i c r a1 a2 step da segs subName subPt subSx subSy subAng
                              xform add-seg)
  (setq segs '())
  (setq ca (cos ang) sa (sin ang))
  (defun xform (pt)
    (list
      (+ ox (- (* (car pt) sx ca) (* (cadr pt) sy sa)))
      (+ oy (+ (* (car pt) sx sa) (* (cadr pt) sy ca)))
    )
  )
  (defun add-seg (pa pb cIdx)
    (if (and pa pb)
      (setq segs (cons (list (car pa) (cadr pa) (car pb) (cadr pb) cIdx) segs))
    )
  )
  (if (and blkName (<= depth maxDepth) (setq blkEnt (tblobjname "BLOCK" blkName)))
    (progn
      (setq blkEnt (entnext blkEnt))
      (while blkEnt
        (setq ed (entget blkEnt))
        (setq etype (cdr (assoc 0 ed)))
        ;; Skip invisible/construction/defpoints geometry
        (if (and (/= (cdr (assoc 60 ed)) 1)
                 (not (wcmatch (strcase (if (assoc 8 ed) (cdr (assoc 8 ed)) "")) "*DEFPOINTS*")))
          (progn
            (setq col (if (and (assoc 62 ed) (> (cdr (assoc 62 ed)) 0) (< (cdr (assoc 62 ed)) 256))
                        (cdr (assoc 62 ed))
                        7))
            (cond
              ((= etype "LINE")
               (add-seg (xform (cdr (assoc 10 ed))) (xform (cdr (assoc 11 ed))) col)
              )
              ((= etype "LWPOLYLINE")
               (setq pts '())
               (foreach item ed
                 (if (= (car item) 10) (setq pts (cons (cdr item) pts)))
               )
               (setq pts (reverse pts))
               (if (> (length pts) 1)
                 (progn
                   (setq i 0)
                   (while (< i (1- (length pts)))
                     (add-seg (xform (nth i pts)) (xform (nth (1+ i) pts)) col)
                     (setq i (1+ i))
                   )
                   ;; Closed polyline?
                   (if (= (logand (if (assoc 70 ed) (cdr (assoc 70 ed)) 0) 1) 1)
                     (add-seg (xform (last pts)) (xform (car pts)) col)
                   )
                 )
               )
              )
              ((= etype "CIRCLE")
               (setq c (cdr (assoc 10 ed)) r (cdr (assoc 40 ed)))
               (if (and c r (> r 0.0))
                 (progn
                   (setq step 16 da (/ (* 2.0 pi) step) i 0)
                   (while (< i step)
                     (setq a1 (* i da) a2 (* (1+ i) da))
                     (add-seg
                       (xform (list (+ (car c) (* r (cos a1))) (+ (cadr c) (* r (sin a1)))))
                       (xform (list (+ (car c) (* r (cos a2))) (+ (cadr c) (* r (sin a2)))))
                       col
                     )
                     (setq i (1+ i))
                   )
                 )
               )
              )
              ((= etype "ARC")
               (setq c (cdr (assoc 10 ed)) r (cdr (assoc 40 ed)))
               (setq a1 (cdr (assoc 50 ed)) a2 (cdr (assoc 51 ed)))
               (if (and c r (> r 0.0) a1 a2)
                 (progn
                   (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
                   (setq step 10 da (/ (- a2 a1) step) i 0)
                   (while (< i step)
                     (setq p1 (+ a1 (* i da)) p2 (+ a1 (* (1+ i) da)))
                     (add-seg
                       (xform (list (+ (car c) (* r (cos p1))) (+ (cadr c) (* r (sin p1)))))
                       (xform (list (+ (car c) (* r (cos p2))) (+ (cadr c) (* r (sin p2)))))
                       col
                     )
                     (setq i (1+ i))
                   )
                 )
               )
              )
              ((= etype "INSERT")
               (setq subName (cdr (assoc 2 ed)))
               (setq subPt (xform (cdr (assoc 10 ed))))
               (setq subSx (* sx (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)))
               (setq subSy (* sy (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)))
               (setq subAng (+ ang (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)))
               (if (and subName (/= (strcase subName) (strcase blkName)))
                 (setq segs (append (arch:collect-blk-segs subName (car subPt) (cadr subPt) subSx subSy subAng (1+ depth) maxDepth) segs))
               )
              )
            )
          )
        )
        (setq blkEnt (entnext blkEnt))
      )
    )
  )
  segs
)

;; Helper: Generate a Mac-native Vector Preview Cache (.vec) for a single .dwg file
(defun arch:gen-vec-for-dwg (dwgPath / vecPath baseName tmpName beforeEnt tempEnt segs
                                       minX minY maxX maxY bw bh s f step idx cnt
                                       oldAttReq oldAttDia oldIns oldSrc oldTgt oldOs)
  (setq vecPath (strcat (vl-filename-directory dwgPath) "/" (vl-filename-base dwgPath) ".vec"))
  (setq baseName (vl-filename-base dwgPath))
  (setq tmpName (strcat "ARCH_PREV_" baseName))

  (setq oldAttReq (getvar "ATTREQ") oldAttDia (getvar "ATTDIA") oldOs (getvar "OSMODE"))
  (setq oldIns (getvar "INSUNITS") oldSrc (getvar "INSUNITSDEFSOURCE") oldTgt (getvar "INSUNITSDEFTARGET"))
  (vl-catch-all-apply 'setvar (list "ATTREQ" 0))
  (vl-catch-all-apply 'setvar (list "ATTDIA" 0))
  (vl-catch-all-apply 'setvar (list "OSMODE" 0))
  (vl-catch-all-apply 'setvar (list "INSUNITS" 0))
  (vl-catch-all-apply 'setvar (list "INSUNITSDEFSOURCE" 0))
  (vl-catch-all-apply 'setvar (list "INSUNITSDEFTARGET" 0))

  ;; Load block definition cleanly if not already in table
  (if (not (tblsearch "BLOCK" tmpName))
    (progn
      (setq beforeEnt (entlast))
      (vl-catch-all-apply
        (function
          (lambda ()
            (vl-cmdf "_.-insert" (strcat tmpName "=" dwgPath) '(950000.0 950000.0 0.0) "1" "1" "0")
          )
        )
       nil)
      (while (> (getvar "CMDACTIVE") 0) (vl-cmdf ""))
      (if (not (equal (entlast) beforeEnt))
        (vl-cmdf "_.erase" (entlast) "")
      )
    )
  )

  (vl-catch-all-apply 'setvar (list "ATTREQ" oldAttReq))
  (vl-catch-all-apply 'setvar (list "ATTDIA" oldAttDia))
  (vl-catch-all-apply 'setvar (list "OSMODE" oldOs))
  (vl-catch-all-apply 'setvar (list "INSUNITS" oldIns))
  (vl-catch-all-apply 'setvar (list "INSUNITSDEFSOURCE" oldSrc))
  (vl-catch-all-apply 'setvar (list "INSUNITSDEFTARGET" oldTgt))

  (setq segs (arch:collect-blk-segs tmpName 0.0 0.0 1.0 1.0 0.0 0 3))
  (if (and segs (> (length segs) 0))
    (progn
      ;; Compute bounding box of all segments
      (setq minX (car (car segs)) maxX minX minY (cadr (car segs)) maxY minY)
      (foreach s segs
        (if (< (nth 0 s) minX) (setq minX (nth 0 s)))
        (if (> (nth 0 s) maxX) (setq maxX (nth 0 s)))
        (if (< (nth 2 s) minX) (setq minX (nth 2 s)))
        (if (> (nth 2 s) maxX) (setq maxX (nth 2 s)))
        (if (< (nth 1 s) minY) (setq minY (nth 1 s)))
        (if (> (nth 1 s) maxY) (setq maxY (nth 1 s)))
        (if (< (nth 3 s) minY) (setq minY (nth 3 s)))
        (if (> (nth 3 s) maxY) (setq maxY (nth 3 s)))
      )
      (setq bw (- maxX minX) bh (- maxY minY))
      (if (< bw 0.0001) (setq bw 1.0))
      (if (< bh 0.0001) (setq bh 1.0))

      ;; Downsample if a block has > 500 segments so DCL renders instantaneously
      (setq step (max 1 (/ (length segs) 500)))
      (setq f (open vecPath "w"))
      (if f
        (progn
          ;; Line 1: aspect ratio (bw / bh)
          (write-line (rtos (/ bw bh) 2 5) f)
          (setq idx 0 cnt 0)
          (foreach s segs
            (if (= (rem idx step) 0)
              (progn
                (write-line
                  (strcat
                    (rtos (/ (- (nth 0 s) minX) bw) 2 4) " "
                    (rtos (/ (- (nth 1 s) minY) bh) 2 4) " "
                    (rtos (/ (- (nth 2 s) minX) bw) 2 4) " "
                    (rtos (/ (- (nth 3 s) minY) bh) 2 4) " "
                    (itoa (nth 4 s))
                  )
                  f
                )
                (setq cnt (1+ cnt))
              )
            )
            (setq idx (1+ idx))
          )
          (close f)
          (> cnt 0)
        )
        nil
      )
    )
    nil
  )
)

;; Helper: Generate .vec previews for all .dwg files in a folder (zero screen flicker!)
(defun arch:generate-previews-in-dir (dirPath forceAll / files f dwgPath vecPath cnt)
  (setq cnt 0)
  (if (and dirPath (vl-file-directory-p dirPath))
    (progn
      (setq files (vl-directory-files dirPath "*.dwg" 1))
      (if (and files (> (length files) 0))
        (foreach f files
          (setq dwgPath (strcat dirPath "/" f))
          (setq vecPath (strcat dirPath "/" (vl-filename-base f) ".vec"))
          (if (or forceAll (not (findfile vecPath)))
            (progn
              (princ (strcat "\n   🖼️ กำลังสร้างพรีวิว: " f " ..."))
              (if (arch:gen-vec-for-dwg dwgPath)
                (setq cnt (1+ cnt))
              )
            )
          )
        )
      )
    )
  )
  cnt
)

;; Command: GENPREV — Batch generate Mac-native .vec vector previews for ALL 10 categories
(defun c:GENPREV (/ cats sub catDir totalCnt c)
  (arch:init-env)
  (setq cats '("Doors" "Windows" "Structure" "Furniture" "Tags" "People" "Trees" "Vehicles" "Animals" "Custom"))
  (setq totalCnt 0)
  (princ "\n=================================================================")
  (princ "\n 🖼️ [ArchSuite] กำลังสร้างภาพพรีวิวลายเส้น (.vec) สำหรับ Mac ให้คลังบล็อกทั้งหมด...")
  (princ "\n=================================================================")
  (foreach sub cats
    (setq catDir (strcat *ARCH_LIB_ROOT* "/" sub))
    (if (vl-file-directory-p catDir)
      (progn
        (setq c (arch:generate-previews-in-dir catDir T))
        (setq totalCnt (+ totalCnt c))
      )
    )
  )
  (arch:restore-env)
  (princ "\n=================================================================")
  (princ (strcat "\n 🎉 [ArchSuite] สร้างภาพพรีวิวเสร็จสมบูรณ์ทั้งหมด " (itoa totalCnt) " บล็อก!"))
  (princ "\n 👉 กดคีย์ลัด 1-9 (หรือ AS) เพื่อเลือกดูภาพพรีวิวใน AutoCAD ได้ทันที!")
  (princ "\n=================================================================\n")
  (princ)
)

;; Helper: Draw Mac-native .vec vector preview inside the DCL image tile using vector_image!
(defun arch:draw-preview-tile (tileKey vecPath blkName / w h pad availW availH f aspect
                                                         drawW drawH offX offY line vals
                                                         x1 y1 x2 y2 col)
  (setq w (dimx_tile tileKey) h (dimy_tile tileKey))
  (start_image tileKey)
  (fill_image 0 0 w h 0)
  (if (and vecPath (findfile vecPath) (setq f (open vecPath "r")))
    (progn
      (setq line (read-line f))
      (setq aspect (if line (atof line) 1.0))
      (if (<= aspect 0.01) (setq aspect 1.0))

      (setq pad 10.0)
      (setq availW (max 10.0 (- w (* 2.0 pad))))
      (setq availH (max 10.0 (- h (* 2.0 pad))))
      (if (> (/ availW availH) aspect)
        (setq drawH availH drawW (* availH aspect))
        (setq drawW availW drawH (/ availW aspect))
      )
      (setq offX (* 0.5 (- w drawW)))
      (setq offY (* 0.5 (- h drawH)))

      (while (setq line (read-line f))
        (setq vals (read (strcat "(" line ")")))
        (if (and vals (>= (length vals) 5))
          (progn
            (setq x1 (fix (+ offX (* (nth 0 vals) drawW))))
            (setq y1 (fix (- h 1 (+ offY (* (nth 1 vals) drawH)))))
            (setq x2 (fix (+ offX (* (nth 2 vals) drawW))))
            (setq y2 (fix (- h 1 (+ offY (* (nth 3 vals) drawH)))))
            (setq col (nth 4 vals))
            (if (or (not (numberp col)) (< col 1) (> col 255)) (setq col 7))
            (vector_image x1 y1 x2 y2 col)
          )
        )
      )
      (close f)
      (end_image)
      (set_tile "txt_status" (strcat "✅ พรีวิว: " blkName " (ดับเบิลคลิกเพื่อวาง)"))
    )
    (progn
      (end_image)
      (set_tile "txt_status" "⚠️ ยังไม่มีพรีวิว — กดปุ่ม '🔄 สร้างพรีวิวหมวดนี้'")
    )
  )
)

;; Helper: Native AutoCAD Visual Preview Picker Dialog (works 100% on macOS 14/15/16!)
(defun arch:open-preview-dialog (subDir catTitle / catPath files baseNames dclFile dclId
                                                   dlgStatus selIdx selectedFile f vecPath)
  (setq catPath (strcat *ARCH_LIB_ROOT* "/" subDir))
  (if (not (vl-file-directory-p catPath)) (vl-mkdir catPath))
  (setq files (vl-directory-files catPath "*.dwg" 1))
  (if files (setq files (vl-sort files '<)))

  (setq dclFile
    (cond
      ((findfile "ArchSuite_Toolbar.dcl"))
      ((and *ARCH_ROOT* (findfile (strcat *ARCH_ROOT* "/ArchSuite_Toolbar.dcl"))))
      (t nil)
    )
  )

  ;; If folder has .dwg files and DCL is available, open Native Visual Preview Dialog
  (if (and (arch:has-dcl) files (> (length files) 0) dclFile (findfile dclFile))
    (progn
      (setq baseNames (mapcar 'vl-filename-base files))
      (setq selIdx 0)
      (setq dclId (load_dialog dclFile))

      ;; Dialog loop: 2 = Generate previews for this category & reopen, 3 = Finder, 1 = Insert, 0 = Cancel
      (setq dlgStatus 2)
      (while (= dlgStatus 2)
        (if (and dclId (>= dclId 0) (new_dialog "arch_preview_dlg" dclId))
          (progn
            (set_tile "dlg_title" (strcat "🔍 ArchSuite - เลือกบล็อก: " catTitle))
            (start_list "lst_blocks")
            (mapcar 'add_list baseNames)
            (end_list)
            (set_tile "lst_blocks" (itoa selIdx))
            (set_tile "txt_count" (strcat "พบทั้งหมด " (itoa (length files)) " บล็อก"))

            ;; Show initial preview for first/selected item
            (setq f (nth selIdx files))
            (setq vecPath (strcat catPath "/" (vl-filename-base f) ".vec"))
            (arch:draw-preview-tile "img_preview" vecPath (vl-filename-base f))

            ;; Callbacks: click updates preview, double-click ($reason = 4) inserts immediately
            (action_tile "lst_blocks"
              "(setq selIdx (atoi $value)) (arch:draw-preview-tile \"img_preview\" (strcat catPath \"/\" (nth selIdx baseNames) \".vec\") (nth selIdx baseNames)) (if (= $reason 4) (done_dialog 1))")
            (action_tile "btn_insert"  "(done_dialog 1)")
            (action_tile "btn_genprev" "(done_dialog 2)")
            (action_tile "btn_finder"  "(done_dialog 3)")
            (action_tile "cancel"      "(done_dialog 0)")

            (setq dlgStatus (start_dialog))

            (if (= dlgStatus 2)
              (progn
                (princ (strcat "\n[ArchSuite] กำลังสร้างภาพพรีวิวหมวด " catTitle "..."))
                (arch:generate-previews-in-dir catPath T)
              )
            )
          )
          (setq dlgStatus 3)
        )
      )
      (if (and dclId (>= dclId 0)) (unload_dialog dclId))

      (cond
        ((= dlgStatus 1)
         (setq selectedFile (strcat catPath "/" (nth selIdx files)))
         (arch:insert-dwg-file selectedFile catTitle)
        )
        ((= dlgStatus 3)
         (setq selectedFile (getfiled (strcat "เลือกบล็อก " catTitle) (strcat catPath "/") "dwg" 8))
         (if selectedFile (arch:insert-dwg-file selectedFile catTitle))
        )
      )
    )
    ;; No DCL (GPB-CAD) -> print numbered list of .dwg files in this category and pick by number
    (if (and files (> (length files) 0))
      (progn
        (princ (strcat "\n========== [" catTitle "] พบ " (itoa (length files)) " บล็อก =========="))
        (setq selIdx 1)
        (foreach f files
          (princ (strcat "\n  " (itoa selIdx) ") " (vl-filename-base f)))
          (setq selIdx (1+ selIdx))
        )
        (princ "\n==========================================================")
        (setq selIdx (getint (strcat "\nพิมพ์หมายเลขบล็อก [1-" (itoa (length files)) "] (หรือ 0 = ยกเลิก): ")))
        (if (and selIdx (>= selIdx 1) (<= selIdx (length files)))
          (progn
            (setq selectedFile (strcat catPath "/" (nth (1- selIdx) files)))
            (arch:insert-dwg-file selectedFile catTitle)
          )
          (princ "\n[ArchSuite] ยกเลิกการเลือกบล็อก")
        )
      )
      (progn
        (princ (strcat "\n[ArchSuite] ไม่พบไฟล์ .dwg ในโฟลเดอร์: " catPath))
        (princ "\n[ArchSuite] หรือพิมพ์ตำแหน่งไฟล์ .dwg ด้วยตนเอง:")
        (setq selectedFile (getfiled (strcat "เลือกบล็อก " catTitle) (strcat catPath "/") "dwg" 8))
        (if selectedFile
          (arch:insert-dwg-file selectedFile catTitle)
        )
      )
    )
  )
)

;; Smart Inserter for Dynamic Block (No "Block already exists" collision)
(defun arch:insert-dwg-file (filePath catName / baseName insPt p2 rotAng sc beforeEnt ent isDyn vlaObj)
  (if (and filePath (findfile filePath))
    (progn
      (setq baseName (vl-filename-base filePath))
      (princ (strcat "\n[ArchSuite] กำลังแทรกบล็อก: " baseName " (" catName ")"))

      ;; 1. Insertion Point
      (setq insPt (getpoint "\nคลิกจุดวางบล็อก (Insertion Point): "))
      (if (not insPt) (progn (arch:restore-env) (exit)))

      ;; 2. Rotation Angle
      (setq p2 (getpoint insPt "\nระบุทิศทาง/มุมหมุน (Rotation Angle) <0°>: "))
      (if p2 (setq rotAng (angle insPt p2)) (setq rotAng 0.0))

      ;; 3. Scale Factor
      (initget 6)
      (setq sc (getreal "\nสเกลของบล็อก (Scale Factor) <1.0>: "))
      (if (not sc) (setq sc 1.0))

      (setq beforeEnt (entlast))

      ;; Method 1: Asterisk insert '*' (Unpacks outer DWG container and avoids "Block already exists" collision)
      (vl-cmdf "_.-insert" (strcat "*" filePath) "_non" insPt (rtos sc 2 4) (angtos rotAng 0 4))

      ;; Method 2 Fallback: If Asterisk insert didn't place, use explicit Redefine syntax "baseName=filePath"
      (if (equal (entlast) beforeEnt)
        (progn
          (if (tblsearch "BLOCK" baseName)
            (vl-cmdf "_.-insert" (strcat baseName "=" filePath) "_non" insPt (rtos sc 2 4) (rtos sc 2 4) (angtos rotAng 0 4))
            (vl-cmdf "_.-insert" filePath "_non" insPt (rtos sc 2 4) (rtos sc 2 4) (angtos rotAng 0 4))
          )
          ;; Check if outer container needs to be exploded
          (setq ent (entlast))
          (if (and ent (not (equal ent beforeEnt)))
            (progn
              (if (and (= (type vlax-ename->vla-object) 'SUBR)
                       (= (type vlax-property-available-p) 'SUBR)
                       (= (type vla-get-IsDynamicBlock) 'SUBR))
                (progn
                  (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                  (setq isDyn (if (and (not (vl-catch-all-error-p vlaObj))
                                       (vlax-property-available-p vlaObj 'IsDynamicBlock))
                                (= (vla-get-IsDynamicBlock vlaObj) :vlax-true)
                                nil))
                  (if (not isDyn)
                    (vl-cmdf "_.explode" ent)
                  )
                )
              )
            )
          )
        )
      )

      (princ (strcat "\n================================================================="))
      (princ (strcat "\n [ArchSuite] วาง Dynamic Block [" baseName "] สำเร็จ 100%!"))
      (princ "\n 👉 จุด Grip และพารามิเตอร์การยืดหดพร้อมใช้งานทันที")
      (princ "\n=================================================================\n")
    )
    (princ "\n[ArchSuite Error] ไม่พบไฟล์บล็อกที่ระบุ")
  )
)

;; Category Browser Engine (Offers Preview Dialog or Command Line Number)
(defun arch:open-cat-library (subDir catTitle / catPath files choice idx selectedFile)
  (setq catPath (strcat *ARCH_LIB_ROOT* "/" subDir))
  (if (not (vl-file-directory-p catPath)) (vl-mkdir catPath))

  ;; Scan for DWG files
  (setq files (vl-directory-files catPath "*.dwg" 1))

  (if (and files (> (length files) 0))
    (progn
      (textscr)
      (princ "\n=================================================================")
      (princ (strcat "\n 📁 คลังบล็อก: " catTitle " (พบ " (itoa (length files)) " รายการ)"))
      (princ "\n=================================================================")
      (setq idx 1)
      (foreach f files
        (princ (strcat "\n [" (itoa idx) "] " (vl-filename-base f)))
        (setq idx (1+ idx))
      )
      (princ "\n [P]  🔍 เลือกไฟล์พร้อมหน้าต่าง Preview (แนะนำ - คมชัดที่สุด)")
      (princ "\n [AS] 🎛️ เปิดแผงปุ่มกดบนหน้าจอ (AS Toolbar)")
      (princ "\n [O]  📂 เปิดโฟลเดอร์นี้ใน Mac Finder")
      (princ "\n=================================================================")

      (initget "P AS O")
      (setq choice (getstring (strcat "\nเลือก [1-" (itoa (length files)) " / P=Preview Dialog / AS=ปุ่มกด / O=Finder] <P>: ")))
      (if (or (not choice) (= choice "")) (setq choice "P"))

      (cond
        ((= (strcase choice) "P")
         (arch:open-preview-dialog subDir catTitle)
        )
        ((= (strcase choice) "AS")
         (c:AS)
        )
        ((= (strcase choice) "O")
         (arch:open-finder catPath)
        )
        (t
         (setq idx (atoi choice))
         (if (and (>= idx 1) (<= idx (length files)))
           (progn
             (setq selectedFile (strcat catPath "/" (nth (1- idx) files)))
             (graphscr)
             (arch:insert-dwg-file selectedFile catTitle)
           )
           (princ "\n[ArchSuite Error] หมายเลขไม่ถูกต้อง")
         )
        )
      )
    )
    (progn
      ;; No files in folder yet
      (princ (strcat "\n[ArchSuite] ยังไม่มีไฟล์ .dwg ในโฟลเดอร์: " catPath))
      (initget "Preview Buttons Finder Cancel")
      (setq choice (getkword "\nต้องการทำอะไร? [Preview(เลือกไฟล์)/Buttons(ปุ่มกด)/Finder(เปิดโฟลเดอร์)/Cancel] <Preview>: "))
      (if (not choice) (setq choice "Preview"))

      (cond
        ((= choice "Preview")
         (arch:open-preview-dialog subDir catTitle)
        )
        ((= choice "Buttons")
         (c:AS)
        )
        ((= choice "Finder")
         (arch:open-finder catPath)
        )
      )
    )
  )
)

;;; ==========================================================================
;;; SECTION 4: CATEGORY SHORTCUT COMMANDS (1-9, 0 / VD, VW, VC, VF, VT, VP, VTR, VV, VAN, ACUST)
;;; ==========================================================================

;; 1. Doors (ประตู)
(defun c:ARCH_DOORS () (arch:init-env) (arch:open-cat-library "Doors" "ประตู (Doors)") (arch:restore-env) (princ))
(defun c:AD () (c:ARCH_DOORS))
(defun c:DOOR () (c:ARCH_DOORS))
(defun c:VD () (arch:open-preview-dialog "Doors" "ประตู (Doors)") (princ))
(defun c:VDOOR () (c:VD))
(defun c:1 () (c:VD))

;; 2. Windows (หน้าต่าง)
(defun c:ARCH_WINDOWS () (arch:init-env) (arch:open-cat-library "Windows" "หน้าต่าง (Windows)") (arch:restore-env) (princ))
(defun c:AW () (c:ARCH_WINDOWS))
(defun c:WIN () (c:ARCH_WINDOWS))
(defun c:VW () (arch:open-preview-dialog "Windows" "หน้าต่าง (Windows)") (princ))
(defun c:VWIN () (c:VW))
(defun c:2 () (c:VW))

;; 3. Structure (เสา/โครงสร้าง)
(defun c:ARCH_STRUCTURE () (arch:init-env) (arch:open-cat-library "Structure" "โครงสร้าง/เสา/คาน (Structure)") (arch:restore-env) (princ))
(defun c:AC () (c:ARCH_STRUCTURE))
(defun c:ACOL () (c:ARCH_STRUCTURE))
(defun c:VC () (arch:open-preview-dialog "Structure" "โครงสร้าง (Structure)") (princ))
(defun c:3 () (c:VC))

;; 4. Furniture (เฟอร์นิเจอร์)
(defun c:ARCH_FURNITURE () (arch:init-env) (arch:open-cat-library "Furniture" "เฟอร์นิเจอร์/สุขภัณฑ์ (Furniture)") (arch:restore-env) (princ))
(defun c:AF () (c:ARCH_FURNITURE))
(defun c:AFURN () (c:ARCH_FURNITURE))
(defun c:VF () (arch:open-preview-dialog "Furniture" "เฟอร์นิเจอร์ (Furniture)") (princ))
(defun c:4 () (c:VF))

;; 5. Tags (สัญลักษณ์)
(defun c:ARCH_TAGS () (arch:init-env) (arch:open-cat-library "Tags" "สัญลักษณ์/Tag (Tags & Annotations)") (arch:restore-env) (princ))
(defun c:AT () (c:ARCH_TAGS))
(defun c:ATAG () (c:ARCH_TAGS))
(defun c:VT () (arch:open-preview-dialog "Tags" "สัญลักษณ์/Tag") (princ))
(defun c:5 () (c:VT))

;; 6. People (คน / สเกลคน)
(defun c:ARCH_PEOPLE () (arch:init-env) (arch:open-cat-library "People" "คน/สเกลคน (People & Entourage)") (arch:restore-env) (princ))
(defun c:APEOPLE () (c:ARCH_PEOPLE))
(defun c:APERS () (c:ARCH_PEOPLE))
(defun c:VP () (arch:open-preview-dialog "People" "คน/สเกลคน (People)") (princ))
(defun c:6 () (c:VP))

;; 7. Trees (ต้นไม้ / แลนด์สเคป)
(defun c:ARCH_TREES () (arch:init-env) (arch:open-cat-library "Trees" "ต้นไม้/แลนด์สเคป (Trees & Landscape)") (arch:restore-env) (princ))
(defun c:ATREE () (c:ARCH_TREES))
(defun c:VTR () (arch:open-preview-dialog "Trees" "ต้นไม้/แลนด์สเคป (Trees)") (princ))
(defun c:VTREE () (c:VTR))
(defun c:7 () (c:VTR))

;; 8. Vehicles (รถยนต์ / ยานพาหนะ)
(defun c:ARCH_VEHICLES () (arch:init-env) (arch:open-cat-library "Vehicles" "รถยนต์/ยานพาหนะ (Vehicles & Cars)") (arch:restore-env) (princ))
(defun c:ACAR () (c:ARCH_VEHICLES))
(defun c:AVEH () (c:ARCH_VEHICLES))
(defun c:VV () (arch:open-preview-dialog "Vehicles" "รถยนต์/ยานพาหนะ (Vehicles)") (princ))
(defun c:VCAR () (c:VV))
(defun c:8 () (c:VV))

;; 9. Animals (สัตว์ / สิ่งมีชีวิต)
(defun c:ARCH_ANIMALS () (arch:init-env) (arch:open-cat-library "Animals" "สัตว์/สิ่งมีชีวิต (Animals & Pets)") (arch:restore-env) (princ))
(defun c:AANIMAL () (c:ARCH_ANIMALS))
(defun c:VAN () (arch:open-preview-dialog "Animals" "สัตว์/สิ่งมีชีวิต (Animals)") (princ))
(defun c:VANIMAL () (c:VAN))
(defun c:9 () (c:VAN))

;; 0. Custom (บล็อกทั่วไป)
(defun c:ARCH_CUSTOM () (arch:init-env) (arch:open-cat-library "Custom" "บล็อกทั่วไป (Custom)") (arch:restore-env) (princ))
(defun c:ACUST () (c:ARCH_CUSTOM))
(defun c:0 () (arch:open-preview-dialog "Custom" "บล็อกทั่วไป (Custom)") (princ))

;;; --------------------------------------------------------------------------
;;; Master Library Navigator (ALIB / LIB / ARCHLIB)
;;; --------------------------------------------------------------------------
(defun c:ARCHLIB (/ catOpt)
  (arch:init-env)
  (textscr)
  (princ "\n=================================================================")
  (princ "\n        🏢 ArchSuite - Architectural Block Library (Mac) 🏢      ")
  (princ "\n=================================================================")
  (princ "\n เลือกหมวดหมู่คลังบล็อกที่ต้องการใช้งาน:")
  (princ "\n")
  (princ "\n [สถาปัตยกรรม & โครงสร้าง]")
  (princ "\n  [1] 🚪 ประตู (Doors)                 -> คีย์ลัด: 1 หรือ VD")
  (princ "\n  [2] 🪟 หน้าต่าง (Windows)            -> คีย์ลัด: 2 หรือ VW")
  (princ "\n  [3] 🏛️ เสา/โครงสร้าง (Structure)     -> คีย์ลัด: 3 หรือ VC")
  (princ "\n  [4] 🛋️ เฟอร์นิเจอร์/สุขภัณฑ์ (Furniture)-> คีย์ลัด: 4 หรือ VF")
  (princ "\n  [5] 🏷️ สัญลักษณ์/Tag (Annotations)   -> คีย์ลัด: 5 หรือ VT")
  (princ "\n")
  (princ "\n [สิ่งแวดล้อม & องค์ประกอบ]")
  (princ "\n  [6] 🚶‍♂️ คน / สเกลคน (People)          -> คีย์ลัด: 6 หรือ VP")
  (princ "\n  [7] 🌳 ต้นไม้ / แลนด์สเคป (Trees)    -> คีย์ลัด: 7 หรือ VTR")
  (princ "\n  [8] 🚗 รถยนต์ / ยานพาหนะ (Vehicles)  -> คีย์ลัด: 8 หรือ VV")
  (princ "\n  [9] 🐕 สัตว์ / สิ่งมีชีวิต (Animals) -> คีย์ลัด: 9 หรือ VAN")
  (princ "\n  [0] 📦 บล็อกทั่วไป (Custom)          -> คีย์ลัด: 0 หรือ ACUST")
  (princ "\n")
  (princ "\n  [AS] 🎛️ เปิดแผงปุ่มกดบนหน้าจอ (Clickable Buttons)    -> AS หรือ ABAR")
  (princ "\n  [S]  💾 บันทึกบล็อกเข้าคลัง (Save to Library)       -> SAVELIB")
  (princ "\n  [O]  📂 เปิดโฟลเดอร์ Library ใน Mac Finder          -> OPENLIB")
  (princ "\n=================================================================")

  (initget "1 2 3 4 5 6 7 8 9 0 AS S O")
  (setq catOpt (getstring "\nเลือกหมวด [1-9, 0 / AS=ปุ่มกด / S=Save / O=Finder] <AS>: "))
  (if (or (not catOpt) (= catOpt "")) (setq catOpt "AS"))

  (cond
    ((= (strcase catOpt) "AS") (c:AS))
    ((= catOpt "1") (c:VD))
    ((= catOpt "2") (c:VW))
    ((= catOpt "3") (c:VC))
    ((= catOpt "4") (c:VF))
    ((= catOpt "5") (c:VT))
    ((= catOpt "6") (c:VP))
    ((= catOpt "7") (c:VTR))
    ((= catOpt "8") (c:VV))
    ((= catOpt "9") (c:VAN))
    ((= catOpt "0") (c:ACUST))
    ((= (strcase catOpt) "S")  (c:SAVELIB))
    ((= (strcase catOpt) "O")  (arch:open-finder *ARCH_LIB_ROOT*))
  )

  (arch:restore-env)
  (princ)
)
(defun c:ALIB () (c:ARCHLIB))
(defun c:LIB () (c:ARCHLIB))

;; Open Finder Folder (OPENLIB)
(defun c:OPENLIB ()
  (arch:open-finder *ARCH_LIB_ROOT*)
  (princ)
)

;; Open Visual Web Gallery (GALLERY / VG)
(defun c:GALLERY (/ galPath)
  (setq galPath (strcat *ARCH_ROOT* "/Library/gallery.html"))
  (if (findfile galPath)
    (arch:open-finder galPath)
    (princ (strcat "\n[ArchSuite Error] ไม่พบไฟล์ gallery.html: " galPath))
  )
  (princ)
)
(defun c:VG () (c:GALLERY))

;;; --------------------------------------------------------------------------
;;; Rock-Solid Foolproof Block Exporter (SAVELIB) - 10 Categories
;;; --------------------------------------------------------------------------
(defun c:SAVELIB (/ ss insPt catNum catSubDir catFolder inputName targetPath)
  (arch:init-env)
  (vl-catch-all-apply 'setvar (list "THUMBSAVE" 1))

  (princ "\n=================================================================")
  (princ "\n 💾 [ArchSuite] บันทึกบล็อก (หรือวัตถุในแบบ) เข้าสู่คลังบล็อก")
  (princ "\n=================================================================")

  ;; 1. Select Objects / Block
  (princ "\n👉 1. ลากเมาส์คลุมเลือกบล็อก หรือวัตถุที่ต้องการบันทึก (Select Objects): ")
  (setq ss (ssget))
  (if (or (not ss) (= (sslength ss) 0))
    (progn
      (princ "\n[ArchSuite Error] ยกเลิกการบันทึก (ไม่ได้เลือกวัตถุ)")
      (arch:restore-env)
      (exit)
    )
  )

  ;; 2. Pick Base Point
  (setq insPt (getpoint "\n👉 2. คลิกจุด Base Point (จุดอ้างอิง เช่น มุมล่าง หรือจุดกึ่งกลาง): "))
  (if (not insPt)
    (progn
      (princ "\n[ArchSuite Error] ยกเลิกการบันทึก (ไม่ได้ระบุ Base Point)")
      (arch:restore-env)
      (exit)
    )
  )

  ;; 3. Choose Category by simple 1-10 number
  (textscr)
  (princ "\n-----------------------------------------------------------------")
  (princ "\n เลือกหมวดหมู่ที่จะบันทึกไฟล์:")
  (princ "\n  [1] 🚪 ประตู (Doors)")
  (princ "\n  [2] 🪟 หน้าต่าง (Windows)")
  (princ "\n  [3] 🏛️ โครงสร้าง/เสา/คาน (Structure)")
  (princ "\n  [4] 🛋️ เฟอร์นิเจอร์/สุขภัณฑ์ (Furniture)")
  (princ "\n  [5] 🏷️ สัญลักษณ์/Tag (Tags)")
  (princ "\n  [6] 🚶‍♂️ คน/สเกลคน (People)")
  (princ "\n  [7] 🌳 ต้นไม้/แลนด์สเคป (Trees)")
  (princ "\n  [8] 🚗 รถยนต์/ยานพาหนะ (Vehicles)")
  (princ "\n  [9] 🐕 สัตว์/สิ่งมีชีวิต (Animals)")
  (princ "\n  [10] 📦 บล็อกทั่วไป (Custom)")
  (princ "\n-----------------------------------------------------------------")

  (initget "1 2 3 4 5 6 7 8 9 10")
  (setq catNum (getstring "\n👉 3. พิมพ์หมายเลขหมวดหมู่ [1-10] <1>: "))
  (if (or (not catNum) (= catNum "")) (setq catNum "1"))

  (cond
    ((= catNum "1")  (setq catSubDir "Doors"))
    ((= catNum "2")  (setq catSubDir "Windows"))
    ((= catNum "3")  (setq catSubDir "Structure"))
    ((= catNum "4")  (setq catSubDir "Furniture"))
    ((= catNum "5")  (setq catSubDir "Tags"))
    ((= catNum "6")  (setq catSubDir "People"))
    ((= catNum "7")  (setq catSubDir "Trees"))
    ((= catNum "8")  (setq catSubDir "Vehicles"))
    ((= catNum "9")  (setq catSubDir "Animals"))
    (t               (setq catSubDir "Custom"))
  )
  (setq catFolder (strcat *ARCH_LIB_ROOT* "/" catSubDir))
  (if (not (vl-file-directory-p catFolder)) (vl-mkdir catFolder))

  ;; 4. Input File Name
  (graphscr)
  (setq inputName (getstring t "\n👉 4. ตั้งชื่อไฟล์บล็อก (File Name e.g. Tree_Palm, Car_Sedan, Person_Standing): "))
  (if (or (not inputName) (= inputName ""))
    (setq inputName (strcat "Block_" (rtos (getvar "CDATE") 2 4)))
  )

  (setq targetPath (strcat catFolder "/" inputName ".dwg"))
  (if (findfile targetPath) (vl-file-delete targetPath))

  ;; 5. Export cleanly via WBLOCK Objects mode & Restore original objects via OOPS
  (vl-cmdf "_.-wblock" targetPath "" "_non" insPt ss "")
  (vl-cmdf "_.oops")

  ;; 6. Auto-capture Mac-native Vector Preview (.vec) right next to the saved .dwg
  (vl-catch-all-apply 'arch:gen-vec-for-dwg (list targetPath))

  (arch:restore-env)

  (textscr)
  (princ "\n=================================================================")
  (princ (strcat "\n 🎉 [ArchSuite] บันทึกบล็อกเข้าคลังสำเร็จ 100%!"))
  (princ (strcat "\n 📁 หมวดหมู่ : " catSubDir))
  (princ (strcat "\n 🏷️ ชื่อไฟล์  : " inputName ".dwg"))
  (princ (strcat "\n 💾 ที่อยู่ไฟล์: " targetPath))
  (princ "\n")
  (princ "\n 👉 สามารถเรียกใช้ได้ทันทีผ่านคีย์ลัด หรือพิมพ์ 'AS' เพื่อเปิดแผงปุ่มกด")
  (princ "\n=================================================================\n")
  (graphscr)
  (princ)
)
(defun c:SAVE_TO_LIB () (c:SAVELIB))

;;; ==========================================================================
;;; SECTION 5: PAPER SPACE SPEED OPTIMIZER & LAYOUT/PLOT ENGINE (Self-Contained)
;;; 100% Native AutoLISP — No Subfolder SECURELOAD Issues (macOS & Windows)
;;; Commands: FASTPS, TURBO, CLEANPS, ALAYOUT, PSETUP, ATB, VPSCALE, VPS, VPLOCK, VPUNLOCK
;;; ==========================================================================

(if (not *ARCH_PS_TURBO*)     (setq *ARCH_PS_TURBO* nil))
(if (not *ARCH_LAST_TB*)      (setq *ARCH_LAST_TB* ""))
(if (not *ARCH_LAST_PAPER*)   (setq *ARCH_LAST_PAPER* "A3"))
(if (not *ARCH_LAST_ORIENT*)  (setq *ARCH_LAST_ORIENT* "Landscape"))
(if (not *ARCH_LAST_CTB*)     (setq *ARCH_LAST_CTB* "monochrome.ctb"))
(if (not *ARCH_LAST_SCALE*)   (setq *ARCH_LAST_SCALE* "100"))
(if (not *ARCH_LAST_PLOTTER*) (setq *ARCH_LAST_PLOTTER* "DWG To PDF.pc3"))
(if (not *ARCH_LAST_VP_MODE*) (setq *ARCH_LAST_VP_MODE* "AUTO"))
(if (not *ARCH_LAST_VP_P1*)   (setq *ARCH_LAST_VP_P1* nil))
(if (not *ARCH_LAST_VP_P2*)   (setq *ARCH_LAST_VP_P2* nil))
(if (not *ARCH_LAST_AUTOFIT*) (setq *ARCH_LAST_AUTOFIT* "0"))
(if (not *ARCH_LAST_M2L_MODE*)(setq *ARCH_LAST_M2L_MODE* "FRAMES"))

;; Pure AutoLISP list index helper (zero dependency on vl-position)
(defun arch:list-index (item lst / i found)
  (setq i 0 found nil)
  (while (and lst (not found))
    (if (equal item (car lst))
      (setq found i)
      (setq i (1+ i) lst (cdr lst))
    )
  )
  (if found found 0)
)

(defun arch:safe-setvar (varName val)
  (vl-catch-all-apply 'setvar (list varName val))
)

(defun arch:layout-cfg-path ()
  (if *ARCH_ROOT* (strcat *ARCH_ROOT* "/.arch_layout_cfg.lsp") nil)
)

(defun arch:layout-load-cfg (/ cfgPath)
  (setq cfgPath (arch:layout-cfg-path))
  (if (and cfgPath (findfile cfgPath))
    (vl-catch-all-apply 'load (list cfgPath))
  )
)

(defun arch:layout-escape-str (s / res i ch)
  (if (or (not s) (/= (type s) 'STR))
    ""
    (progn
      (setq res "" i 1)
      (while (<= i (strlen s))
        (setq ch (substr s i 1))
        (cond
          ((= ch "\\") (setq res (strcat res "\\\\")))
          ((= ch "\"") (setq res (strcat res "\\\"")))
          (t (setq res (strcat res ch)))
        )
        (setq i (1+ i))
      )
      res
    )
  )
)

(defun arch:layout-save-cfg (/ cfgPath f)
  (setq cfgPath (arch:layout-cfg-path))
  (if cfgPath
    (progn
      (setq f (open cfgPath "w"))
      (if f
        (progn
          (write-line (strcat "(setq *ARCH_LAST_TB* \""      (arch:layout-escape-str *ARCH_LAST_TB*)      "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_PAPER* \""   (arch:layout-escape-str *ARCH_LAST_PAPER*)   "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_ORIENT* \""  (arch:layout-escape-str *ARCH_LAST_ORIENT*)  "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_CTB* \""     (arch:layout-escape-str *ARCH_LAST_CTB*)     "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_SCALE* \""   (arch:layout-escape-str *ARCH_LAST_SCALE*)   "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_PLOTTER* \"" (arch:layout-escape-str *ARCH_LAST_PLOTTER*) "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_VP_MODE* \"" (arch:layout-escape-str *ARCH_LAST_VP_MODE*) "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_AUTOFIT* \"" (arch:layout-escape-str *ARCH_LAST_AUTOFIT*) "\")") f)
          (write-line (strcat "(setq *ARCH_LAST_M2L_MODE* \"" (arch:layout-escape-str *ARCH_LAST_M2L_MODE*) "\")") f)
          (if (and *ARCH_LAST_VP_P1* *ARCH_LAST_VP_P2*)
            (progn
              (write-line (strcat "(setq *ARCH_LAST_VP_P1* (list " (rtos (car *ARCH_LAST_VP_P1*) 2 3) " " (rtos (cadr *ARCH_LAST_VP_P1*) 2 3) " 0.0))") f)
              (write-line (strcat "(setq *ARCH_LAST_VP_P2* (list " (rtos (car *ARCH_LAST_VP_P2*) 2 3) " " (rtos (cadr *ARCH_LAST_VP_P2*) 2 3) " 0.0))") f)
            )
          )
          (close f)
        )
      )
    )
  )
)

(arch:layout-load-cfg)

;; Disable "Display plot styles" bit (bit 2 of DXF 70) on all Paper Space Layouts
(defun arch:disable-display-plotstyles (/ layDict item layEname ed flags newFlags cnt)
  (setq cnt 0)
  (setq layDict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
  (if layDict
    (foreach item layDict
      (if (= (car item) 350)
        (progn
          (setq layEname (cdr item))
          (setq ed (entget layEname))
          (if (and ed (assoc 70 ed))
            (progn
              (setq flags (cdr (assoc 70 ed)))
              (if (and (= (logand flags 1024) 0) (/= (logand flags 2) 0))
                (progn
                  (setq newFlags (logand flags (~ 2)))
                  (if (vl-catch-all-apply 'entmod (list (subst (cons 70 newFlags) (assoc 70 ed) ed)))
                    (setq cnt (1+ cnt))
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  cnt
)

(defun arch:apply-fast-ps (/ disabledCnt)
  (arch:safe-setvar "VTENABLE"            0)
  (arch:safe-setvar "LINESMOOTHING"       0)
  (arch:safe-setvar "HQGEOM"              0)
  (arch:safe-setvar "SELECTIONPREVIEW"    0)
  (arch:safe-setvar "SELECTIONEFFECT"     0)
  (arch:safe-setvar "PRESELECTIONEFFECT"  0)
  (arch:safe-setvar "TRANSPARENCYDISPLAY" 0)
  (arch:safe-setvar "LWDISPLAY"           0)
  ;; Keep PSLTSCALE=0 for Meter drawings so dashed/dotted linetypes match Model Space on print
  (if (or (not *ARCH_UNIT_SCALE*) (<= *ARCH_UNIT_SCALE* 10.0))
    (arch:safe-setvar "PSLTSCALE" 0)
  )
  (arch:safe-setvar "ROLLOVERTIPS"        0)
  (arch:safe-setvar "QPMODE"              0)
  (arch:safe-setvar "HPQUICKPREVIEW"      0)
  (arch:safe-setvar "LAYOUTREGENCTL"      2)
  (arch:safe-setvar "WHIPTHREAD"          3)
  (setq disabledCnt (arch:disable-display-plotstyles))
  (setq *ARCH_PS_TURBO* T)
  disabledCnt
)

(defun arch:restore-normal-ps ()
  (arch:safe-setvar "VTENABLE"            3)
  (arch:safe-setvar "LINESMOOTHING"       1)
  (arch:safe-setvar "HQGEOM"              1)
  (arch:safe-setvar "SELECTIONPREVIEW"    3)
  (arch:safe-setvar "SELECTIONEFFECT"     1)
  (arch:safe-setvar "PRESELECTIONEFFECT"  1)
  (arch:safe-setvar "TRANSPARENCYDISPLAY" 1)
  (arch:safe-setvar "ROLLOVERTIPS"        1)
  (arch:safe-setvar "HPQUICKPREVIEW"      1)
  (setq *ARCH_PS_TURBO* nil)
)

(defun c:FASTPS (/ disabledCnt)
  (arch:init-env)
  (if *ARCH_PS_TURBO*
    (progn
      (arch:restore-normal-ps)
      (vl-cmdf "_.regenall")
      (princ "\n=================================================================")
      (princ "\n 🎨 [ArchSuite] ปิดโหมด Turbo — กลับสู่การแสดงผลปกติ (Normal Mode)")
      (princ "\n=================================================================\n")
    )
    (progn
      (setq disabledCnt (arch:apply-fast-ps))
      (vl-cmdf "_.regenall")
      (princ "\n=================================================================")
      (princ "\n ⚡ [ArchSuite] เปิดโหมดเร่งความเร็ว Paper Space (TURBO MODE) สำเร็จ!")
      (princ "\n   • ปิดแอนิเมชันซูม (VTENABLE=0) & ลดรอยหยักเส้น (LINESMOOTHING=0)")
      (princ "\n   • ปิดไฮไลต์เมาส์ (SELECTIONPREVIEW=0) & LWDISPLAY=0 (เส้นคมไม่หนา)")
      (princ "\n   • เปิดแคช Layout ใน RAM (LAYOUTREGENCTL=2) & Multi-core (WHIPTHREAD=3)")
      (if (> disabledCnt 0)
        (princ (strcat "\n   • ปิด 'Display plot styles' อัตโนมัติแล้ว " (itoa disabledCnt) " หน้า Layout"))
      )
      (princ "\n 👉 พิมพ์ 'FASTPS' อีกครั้งเพื่อสลับกลับโหมดแสดงผลปกติ")
      (princ "\n=================================================================\n")
    )
  )
  (arch:restore-env)
  (princ)
)
(defun c:TURBO () (c:FASTPS))

(defun c:CLEANPS (/ disabledCnt)
  (arch:init-env)
  (princ "\n[ArchSuite] กำลังล้างขยะไฟล์ที่ทำให้ Paper Space ช้า...")
  (vl-catch-all-apply 'vl-cmdf (list "_.-scalelistedit" "_R" "_Y" "_E"))
  (vl-catch-all-apply 'vl-cmdf (list "_.-purge" "_A" "*" "_N"))
  (vl-catch-all-apply 'vl-cmdf (list "_.-purge" "_R" "*" "_N"))
  (arch:safe-setvar "LAYOUTREGENCTL" 2)
  (arch:safe-setvar "WHIPTHREAD" 3)
  (arch:safe-setvar "LWDISPLAY" 0)
  (setq disabledCnt (arch:disable-display-plotstyles))
  (vl-cmdf "_.regenall")
  (arch:restore-env)
  (princ "\n=================================================================")
  (princ "\n 🧹 [ArchSuite] ล้างขยะไฟล์และปรับจูน Layout เสร็จเรียบร้อย!")
  (princ "\n   • รีเซ็ต Annotation Scale List ขยะ + Purge เรียบร้อย")
  (princ "\n   • ตั้งค่า Layout Cache (LAYOUTREGENCTL=2) & LWDISPLAY=0 แล้ว")
  (if (> disabledCnt 0)
    (princ (strcat "\n   • ปิด 'Display plot styles' แล้ว " (itoa disabledCnt) " หน้า Layout"))
  )
  (princ "\n=================================================================\n")
  (princ)
)

;; Command: FIXGRIP — Fix Grips / Dimension Selection Freeze on AutoCAD 2024 Mac
(defun c:FIXGRIP ()
  (arch:init-env)
  (arch:safe-setvar "GRIPS"               2) ; Show full blue grips (endpoints, midpoints, dim text)
  (arch:safe-setvar "PICKFIRST"           1) ; Noun/verb selection enabled
  (arch:safe-setvar "PICKADD"             2) ; Standard multi-select
  (arch:safe-setvar "DRAGMODE"            2) ; Auto drag preview
  (arch:safe-setvar "GRIPMULTIFUNCTIONAL" 0) ; Disable hover grip popup that freezes Dimension on Mac
  (arch:safe-setvar "DYNMODE"             0) ; Disable Dynamic Input (fixes macOS Sonoma/Sequoia hang)
  (arch:safe-setvar "SELECTIONCYCLING"    0) ; Disable overlapping selection popup freeze
  (arch:safe-setvar "AUTOPLACEMENT"       0) ; Disable auto-placement lag
  (arch:safe-setvar "SELECTIONEFFECT"     0) ; Disable glowing selection GPU lag
  (arch:safe-setvar "QPMODE"              0) ; Disable Quick Properties popup
  (arch:restore-env)

  (princ "\n=================================================================")
  (princ "\n 🛠️ [ArchSuite] แก้ไขอาการจับเส้น / ตัวเลข Dimension ค้าง (FIXGRIP) สำเร็จ!")
  (princ "\n   • GRIPS=2, PICKFIRST=1, PICKADD=2, DRAGMODE=2 (คืนจุดจับสีฟ้าปกติ)")
  (princ "\n   • GRIPMULTIFUNCTIONAL=0 & DYNMODE=0 (แก้บั๊กค้างบน AutoCAD 2024 Mac)")
  (princ "\n   • SELECTIONCYCLING=0, AUTOPLACEMENT=0, SELECTIONEFFECT=0, QPMODE=0")
  (princ "\n 💡 ทิป: สลับคีย์บอร์ดเป็นภาษาอังกฤษ (EN) และลองปิดแผง Properties (PROPERTIESCLOSE) หากยังหน่วง")
  (princ "\n=================================================================\n")
  (princ)
)

;; Split colon/semicolon separated AutoCAD environment path string
(defun arch:split-env-paths (str / res cur i ch)
  (setq res '() cur "" i 1)
  (if (and str (= (type str) 'STR))
    (while (<= i (strlen str))
      (setq ch (substr str i 1))
      (if (or (= ch ";") (= ch ":"))
        (progn
          (if (/= cur "") (setq res (cons cur res)))
          (setq cur "")
        )
        (setq cur (strcat cur ch))
      )
      (setq i (1+ i))
    )
  )
  (if (/= cur "") (setq res (cons cur res)))
  (reverse res)
)

;; Dynamically scan ALL .ctb / .stb Plot Style files on this machine
(defun arch:scan-plotstyles (/ dirs res d files f defaults dwgDir)
  (if (not (arch:has-dcl))
    '("monochrome.ctb" "acad.ctb" "Grayscale.ctb" "None")
    (progn
      (setq dirs (arch:split-env-paths (getenv "PrinterStyleSheetDir")))
      (setq dwgDir (getvar "DWGPREFIX"))
      (if (and dwgDir (/= dwgDir "")) (setq dirs (append dirs (list dwgDir))))
      (if *ARCH_ROOT*
        (setq dirs (append dirs (list *ARCH_ROOT* (strcat *ARCH_ROOT* "/PlotStyles"))))
      )
      (setq res '())
      (foreach d dirs
        (if (and d (vl-file-directory-p d))
          (progn
            (setq files (vl-directory-files d "*.ctb" 1))
            (if files
              (foreach f files
                (if (not (member f res)) (setq res (append res (list f))))
              )
            )
            (setq files (vl-directory-files d "*.stb" 1))
            (if files
              (foreach f files
                (if (not (member f res)) (setq res (append res (list f))))
              )
            )
          )
        )
      )
      ;; Ensure standard defaults are always available
      (setq defaults '("monochrome.ctb" "acad.ctb" "Grayscale.ctb" "None"))
      (foreach f defaults
        (if (not (member f res)) (setq res (append res (list f))))
      )
      res
    )
  )
)

;; Dynamically scan ALL .pc3 Plotter files on this machine (PDF plotters first)
(defun arch:scan-plotters (/ dirs pdfList otherList d files f defaults)
  (if (not (arch:has-dcl))
    '("CADCraft PDF" "CADCraft PNG" "CADCraft SVG")
    (progn
      (setq dirs (arch:split-env-paths (getenv "PrinterConfigDir")))
  (setq pdfList '() otherList '())
  (foreach d dirs
    (if (and d (vl-file-directory-p d))
      (progn
        (setq files (vl-directory-files d "*.pc3" 1))
        (if files
          (foreach f files
            (if (wcmatch (strcase f) "*PDF*")
              (if (not (member f pdfList)) (setq pdfList (append pdfList (list f))))
              (if (not (member f otherList)) (setq otherList (append otherList (list f))))
            )
          )
        )
      )
    )
  )
  (setq defaults '("DWG To PDF.pc3" "AutoCAD PDF (General Documentation).pc3" "AutoCAD PDF (High Quality Print).pc3"))
  (if (= (length pdfList) 0)
    (setq pdfList defaults)
  )
  (append pdfList otherList)
    )
  )
)

;; Returns (list (list candidateMediaNames...) widthMM heightMM)
(defun arch:get-paper-spec (paperKey)
  (cond
    ((= paperKey "A4")
     (list (list "ISO full bleed A4 (297.00 x 210.00 MM)"
                 "ISO A4 (297.00 x 210.00 MM)"
                 "ISO full bleed A4 (210.00 x 297.00 MM)"
                 "ISO A4 (210.00 x 297.00 MM)")
           297.0 210.0))
    ((= paperKey "A3")
     (list (list "ISO full bleed A3 (420.00 x 297.00 MM)"
                 "ISO A3 (420.00 x 297.00 MM)"
                 "ISO full bleed A3 (297.00 x 420.00 MM)"
                 "ISO A3 (297.00 x 420.00 MM)")
           420.0 297.0))
    ((= paperKey "A2")
     (list (list "ISO full bleed A2 (594.00 x 420.00 MM)"
                 "ISO A2 (594.00 x 420.00 MM)"
                 "ISO full bleed A2 (420.00 x 594.00 MM)"
                 "ISO A2 (420.00 x 594.00 MM)")
           594.0 420.0))
    ((= paperKey "A1")
     (list (list "ISO full bleed A1 (841.00 x 594.00 MM)"
                 "ISO A1 (841.00 x 594.00 MM)"
                 "ISO full bleed A1 (594.00 x 841.00 MM)"
                 "ISO A1 (594.00 x 841.00 MM)")
           841.0 594.0))
    ((= paperKey "A0")
     (list (list "ISO full bleed A0 (1189.00 x 841.00 MM)"
                 "ISO A0 (1189.00 x 841.00 MM)"
                 "ISO full bleed A0 (841.00 x 1189.00 MM)"
                 "ISO A0 (841.00 x 1189.00 MM)")
           1189.0 841.0))
    (t
     (list (list "ISO full bleed A3 (420.00 x 297.00 MM)"
                 "ISO A3 (420.00 x 297.00 MM)")
           420.0 297.0))
  )
)

;; Read actual paper size (width height) in mm from Layout DXF 44 & 45
(defun arch:get-layout-paper-mm (layName / layDict item layEname ed w h)
  (setq layDict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
  (setq w 0.0 h 0.0)
  (if layDict
    (progn
      (setq item (member (cons 3 layName) layDict))
      (if (and item (cdr item) (= (caadr item) 350))
        (progn
          (setq layEname (cdadr item))
          (setq ed (entget layEname))
          (if (assoc 44 ed) (setq w (cdr (assoc 44 ed))))
          (if (assoc 45 ed) (setq h (cdr (assoc 45 ed))))
        )
      )
    )
  )
  (list w h)
)

(defun arch:ensure-vport-layer ()
  (if (not (tblsearch "LAYER" "A-VPORT"))
    (vl-cmdf "_.-layer" "_m" "A-VPORT" "_c" "8" "A-VPORT" "_p" "_n" "A-VPORT" "")
    (vl-cmdf "_.-layer" "_p" "_n" "A-VPORT" "")
  )
  (setvar "CLAYER" "A-VPORT")
)

(defun arch:ensure-tb-layer ()
  (if (not (tblsearch "LAYER" "A-TITLEBLOCK"))
    (vl-cmdf "_.-layer" "_m" "A-TITLEBLOCK" "_c" "7" "A-TITLEBLOCK" "")
  )
  (setvar "CLAYER" "A-TITLEBLOCK")
)

(defun arch:calc-xp-scale (denom)
  (if (and *ARCH_UNIT_SCALE* (> *ARCH_UNIT_SCALE* 100.0))
    (/ 1.0 (float denom))
    (/ 1000.0 (float denom))
  )
)

;; Single attempt of -plot with a specific mediaName and tail mode
;; tailMode 'PDF_FILE = sends "" for "Enter file name <...pdf>:" before Save=Yes, Proceed=No
;; tailMode 'DIRECT   = sends Save=Yes, Proceed=No directly
;; tailMode 'NON_FILE = sends WriteToFile=No, Save=Yes, Proceed=No
(defun arch:try-plot-setup (layName plotterName mediaName orientCode ctbArg tailMode / guard)
  (vl-catch-all-apply
    (function
      (lambda ()
        (cond
          ((= tailMode 'PDF_FILE)
           (vl-cmdf
             "_.-plot" "_Yes" layName plotterName mediaName "_Millimeters"
             orientCode "_No" "_Layout" "1:1" "0,0"
             "_Yes" ctbArg "_Yes" "_No" "_No" "_No"
             "" "_Yes" "_No"
           )
          )
          ((= tailMode 'NON_FILE)
           (vl-cmdf
             "_.-plot" "_Yes" layName plotterName mediaName "_Millimeters"
             orientCode "_No" "_Layout" "1:1" "0,0"
             "_Yes" ctbArg "_Yes" "_No" "_No" "_No"
             "_No" "_Yes" "_No"
           )
          )
          (t
           (vl-cmdf
             "_.-plot" "_Yes" layName plotterName mediaName "_Millimeters"
             orientCode "_No" "_Layout" "1:1" "0,0"
             "_Yes" ctbArg "_Yes" "_No" "_No" "_No"
             "_Yes" "_No"
           )
          )
        )
      )
    )
   nil)
  (setq guard 0)
  (while (and (> (getvar "CMDACTIVE") 0) (< guard 15))
    (vl-cmdf "")
    (setq guard (1+ guard))
  )
)

;; Apply Page Setup & VERIFY paper size via Layout DXF 44/45 (auto-retries prompt, CTB & media variants)
(defun arch:apply-page-setup (layName plotterName paperKey orientStr ctbName
                              / spec mediaList targetW targetH orientCode ctbArg
                                curSize curMax targetMax ok mediaName modes mode
                                tryCtb ctbCandidates tryPlotter)
  (setq spec (arch:get-paper-spec paperKey))
  (setq mediaList (car spec))
  (setq targetW (cadr spec))
  (setq targetH (caddr spec))
  (setq targetMax (max targetW targetH))
  (setq orientCode (if (= (strcase orientStr) "PORTRAIT") "_Portrait" "_Landscape"))
  (setq ctbArg (if (or (not ctbName) (= ctbName "") (= (strcase ctbName) "NONE")) "." ctbName))

  (setq ok nil)
  (if (not (arch:has-dcl))
    ;; GPB-CAD fast path: try paperKey directly with requested CTB, then monochrome.ctb, then "." (None)
    (progn
      (setq ctbCandidates (list ctbArg))
      (if (not (member "monochrome.ctb" ctbCandidates))
        (setq ctbCandidates (append ctbCandidates '("monochrome.ctb")))
      )
      (if (not (member "." ctbCandidates))
        (setq ctbCandidates (append ctbCandidates '(".")))
      )
      (foreach tryPlotter (if (= plotterName "CADCraft PDF") (list plotterName) (list plotterName "CADCraft PDF"))
        (foreach tryCtb ctbCandidates
          (if (not ok)
            (progn
              (arch:try-plot-setup layName tryPlotter paperKey orientCode tryCtb 'NON_FILE)
              (setq curSize (arch:get-layout-paper-mm layName))
              (setq curMax (max (car curSize) (cadr curSize)))
              (if (< (abs (- curMax targetMax)) 6.0)
                (progn
                  (setq ok T)
                  (if (/= tryCtb ctbArg)
                    (princ (strcat "\n⚠️ ไม่พบไฟล์ Plot Style \"" ctbArg "\" ใน GPB-CAD — สลับใช้ \"" (if (= tryCtb ".") "None" tryCtb) "\" แทนเพื่อให้ได้ขนาดกระดาษ " paperKey " ถูกต้อง"))
                  )
                )
              )
            )
          )
        )
      )
    )
    ;; AutoCAD path
    (progn
      (while (and mediaList (not ok))
        (setq mediaName (car mediaList))
        (setq mediaList (cdr mediaList))
        (setq modes '(PDF_FILE NON_FILE DIRECT))
        (while (and modes (not ok))
          (setq mode (car modes))
          (setq modes (cdr modes))
          (arch:try-plot-setup layName plotterName mediaName orientCode ctbArg mode)
          (setq curSize (arch:get-layout-paper-mm layName))
          (setq curMax (max (car curSize) (cadr curSize)))
          (if (< (abs (- curMax targetMax)) 6.0)
            (setq ok T)
          )
        )
      )
      ;; Fallback plotter if user's chosen plotter didn't accept the ISO size
      (if (and (not ok) (/= (strcase plotterName) "DWG TO PDF.PC3"))
        (progn
          (foreach mode '(PDF_FILE NON_FILE DIRECT)
            (if (not ok)
              (progn
                (arch:try-plot-setup layName "DWG To PDF.pc3" (car (car spec)) orientCode ctbArg mode)
                (setq curSize (arch:get-layout-paper-mm layName))
                (setq curMax (max (car curSize) (cadr curSize)))
                (if (< (abs (- curMax targetMax)) 6.0) (setq ok T))
              )
            )
          )
        )
      )
    )
  )

  (arch:safe-setvar "LWDISPLAY" 0)
  ;; Keep PSLTSCALE=0 for Meter drawings so dashed/dotted linetypes don't become 10x denser on print
  (if (or (not *ARCH_UNIT_SCALE*) (<= *ARCH_UNIT_SCALE* 10.0))
    (arch:safe-setvar "PSLTSCALE" 0)
  )
  (arch:disable-display-plotstyles)
  ok
)

(defun arch:insert-titleblock-file (tbPath insPt tbScale
                                    / oldAttReq oldAttDia oldInsUnits oldSrc oldTgt
                                      baseName uniqName beforeEnt ok)
  (cond
    ((or (not tbPath) (= tbPath ""))
     nil
    )
    ((not (findfile tbPath))
     (princ (strcat "\n   ⚠️ [ArchSuite] ไม่พบไฟล์ Title Block ตามพาธ: " tbPath))
     (princ "\n      💡 กรุณากดปุ่ม Browse เพื่อเลือกไฟล์ Title Block บนเครื่องนี้ใหม่")
     nil
    )
    (t
     (setq oldAttReq   (getvar "ATTREQ"))
     (setq oldAttDia   (getvar "ATTDIA"))
     (setq oldInsUnits (getvar "INSUNITS"))
     (setq oldSrc      (getvar "INSUNITSDEFSOURCE"))
     (setq oldTgt      (getvar "INSUNITSDEFTARGET"))
     (arch:safe-setvar "ATTREQ" 0)
     (arch:safe-setvar "ATTDIA" 0)
     ;; Disable AutoCAD unit auto-scaling during insert (prevents 1000x / 0.001x shrink or blowup)
     (arch:safe-setvar "INSUNITS" 0)
     (arch:safe-setvar "INSUNITSDEFSOURCE" 0)
     (arch:safe-setvar "INSUNITSDEFTARGET" 0)
     (arch:ensure-tb-layer)

     (setq baseName (vl-filename-base tbPath))
     (setq uniqName (strcat "ARCH_TB_" baseName))
     (setq beforeEnt (entlast))
     (setq ok nil)

     ;; Method 1: Insert with unique prefixed block name (avoids self-referencing block error)
     (vl-catch-all-apply
       (function
         (lambda ()
           (if (tblsearch "BLOCK" uniqName)
             (vl-cmdf "_.-insert" uniqName "_non" insPt (rtos tbScale 2 4) (rtos tbScale 2 4) "0")
             (vl-cmdf "_.-insert" (strcat uniqName "=" tbPath) "_non" insPt (rtos tbScale 2 4) (rtos tbScale 2 4) "0")
           )
         )
       )
      nil)
     (while (> (getvar "CMDACTIVE") 0) (vl-cmdf ""))
     (if (not (equal (entlast) beforeEnt)) (setq ok T))

     ;; Method 2 Fallback: Asterisk insert '*' (unpacks outer DWG container directly)
     (if (not ok)
       (progn
         (vl-catch-all-apply
           (function
             (lambda ()
               (vl-cmdf "_.-insert" (strcat "*" tbPath) "_non" insPt (rtos tbScale 2 4) "0")
             )
           )
          nil)
         (while (> (getvar "CMDACTIVE") 0) (vl-cmdf ""))
         (if (not (equal (entlast) beforeEnt)) (setq ok T))
       )
     )

     ;; Method 3 Fallback: Direct path insert with uniform scale
     (if (not ok)
       (progn
         (vl-catch-all-apply
           (function
             (lambda ()
               (vl-cmdf "_.-insert" tbPath "_non" insPt (rtos tbScale 2 4) "0")
             )
           )
          nil)
         (while (> (getvar "CMDACTIVE") 0) (vl-cmdf ""))
         (if (not (equal (entlast) beforeEnt)) (setq ok T))
       )
     )

     (arch:safe-setvar "ATTREQ" oldAttReq)
     (arch:safe-setvar "ATTDIA" oldAttDia)
     (arch:safe-setvar "INSUNITS" oldInsUnits)
     (arch:safe-setvar "INSUNITSDEFSOURCE" oldSrc)
     (arch:safe-setvar "INSUNITSDEFTARGET" oldTgt)
     ok
    )
  )
)

;; Pure AutoLISP Bounding Box (100% Mac-safe, no COM/ActiveX required)
;; Supports LWPOLYLINE, POLYLINE, LINE, CIRCLE, ARC, and INSERT (Block Reference)
;; Returns (list (list minX minY 0.0) (list maxX maxY 0.0)) or nil
(defun arch:get-ent-bbox (ent / ed etype pts minX minY maxX maxY p r blkName blkEnt subEd subType
                              insPt sx sy ang ca sa add-pt xform-pt)
  (defun add-pt (pt)
    (if (and pt (numberp (car pt)) (numberp (cadr pt)))
      (progn
        (if (or (not minX) (< (car pt) minX))  (setq minX (car pt)))
        (if (or (not maxX) (> (car pt) maxX))  (setq maxX (car pt)))
        (if (or (not minY) (< (cadr pt) minY)) (setq minY (cadr pt)))
        (if (or (not maxY) (> (cadr pt) maxY)) (setq maxY (cadr pt)))
      )
    )
  )
  (defun xform-pt (pt)
    (if (and pt (numberp (car pt)) (numberp (cadr pt)))
      (list
        (+ (car insPt)  (- (* (car pt) sx ca) (* (cadr pt) sy sa)))
        (+ (cadr insPt) (+ (* (car pt) sx sa) (* (cadr pt) sy ca)))
        0.0
      )
      nil
    )
  )
  (if (and ent (setq ed (entget ent)))
    (progn
      (setq etype (cdr (assoc 0 ed)))
      (cond
        ((= etype "LWPOLYLINE")
         (foreach item ed
           (if (= (car item) 10) (add-pt (cdr item)))
         )
        )
        ((= etype "POLYLINE")
         (setq blkEnt (entnext ent))
         (while (and blkEnt (setq subEd (entget blkEnt)) (/= (cdr (assoc 0 subEd)) "SEQEND"))
           (if (= (cdr (assoc 0 subEd)) "VERTEX")
             (add-pt (cdr (assoc 10 subEd)))
           )
           (setq blkEnt (entnext blkEnt))
         )
        )
        ((= etype "LINE")
         (add-pt (cdr (assoc 10 ed)))
         (add-pt (cdr (assoc 11 ed)))
        )
        ((or (= etype "CIRCLE") (= etype "ARC"))
         (setq p (cdr (assoc 10 ed)) r (cdr (assoc 40 ed)))
         (if (and p r)
           (progn
             (add-pt (list (- (car p) r) (- (cadr p) r) 0.0))
             (add-pt (list (+ (car p) r) (+ (cadr p) r) 0.0))
           )
         )
        )
        ((= etype "INSERT")
         (setq blkName (cdr (assoc 2 ed)))
         (setq insPt (cdr (assoc 10 ed)))
         (setq sx (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0))
         (setq sy (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0))
         (setq ang (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
         (setq ca (cos ang) sa (sin ang))
         (setq blkEnt (tblobjname "BLOCK" blkName))
         (if blkEnt
           (progn
             (setq blkEnt (entnext blkEnt))
             (while blkEnt
               (setq subEd (entget blkEnt))
               (setq subType (cdr (assoc 0 subEd)))
               (cond
                 ((= subType "LWPOLYLINE")
                  (foreach item subEd
                    (if (= (car item) 10) (add-pt (xform-pt (cdr item))))
                  )
                 )
                 ((= subType "LINE")
                  (add-pt (xform-pt (cdr (assoc 10 subEd))))
                  (add-pt (xform-pt (cdr (assoc 11 subEd))))
                 )
                 ((or (= subType "CIRCLE") (= subType "ARC"))
                  (setq p (cdr (assoc 10 subEd)) r (cdr (assoc 40 subEd)))
                  (if (and p r)
                    (progn
                      (add-pt (xform-pt (list (- (car p) r) (- (cadr p) r) 0.0)))
                      (add-pt (xform-pt (list (+ (car p) r) (+ (cadr p) r) 0.0)))
                    )
                  )
                 )
                 ((= subType "TEXT")
                  (add-pt (xform-pt (cdr (assoc 10 subEd))))
                 )
               )
               (setq blkEnt (entnext blkEnt))
             )
           )
         )
        )
      )
    )
  )
  (if (and minX minY maxX maxY)
    (list (list minX minY 0.0) (list maxX maxY 0.0))
    nil
  )
)

;; Auto-Fit Title Block proportionally onto target paper (wMM x hMM) & center cleanly
(defun arch:autofit-titleblock (tbEnt wMM hMM / bbox minPt maxPt bw bh fitSc newW newH tgtX tgtY)
  (setq bbox (arch:get-ent-bbox tbEnt))
  (if bbox
    (progn
      (setq minPt (car bbox) maxPt (cadr bbox))
      (setq bw (- (car maxPt) (car minPt)))
      (setq bh (- (cadr maxPt) (cadr minPt)))
      (if (and (> bw 0.0001) (> bh 0.0001))
        (progn
          (setq fitSc (min (/ (float wMM) bw) (/ (float hMM) bh)))
          (if (> (abs (- fitSc 1.0)) 0.01)
            (vl-cmdf "_.scale" tbEnt "" "_non" minPt (rtos fitSc 2 6))
          )
          (setq newW (* bw fitSc) newH (* bh fitSc))
          (setq tgtX (* 0.5 (- (float wMM) newW)))
          (setq tgtY (* 0.5 (- (float hMM) newH)))
          (if (or (> (abs (- (car minPt) tgtX)) 0.5) (> (abs (- (cadr minPt) tgtY)) 0.5))
            (vl-cmdf "_.move" tbEnt "" "_non" minPt "_non" (list tgtX tgtY 0.0))
          )
          fitSc
        )
        nil
      )
    )
    nil
  )
)

;; Create Scaled & Locked Viewport (Meters -> mm)
;; If modelCenterPt is provided, centers directly on that Model Space point at exact XP scale!
(defun arch:set-vp-ent-scale (vpEnt denom modelCenterPt / ed vpH xpVal viewH)
  (setq ed (entget vpEnt))
  (if (and ed (= (cdr (assoc 0 ed)) "VIEWPORT"))
    (progn
      (setq vpH (cdr (assoc 41 ed)))
      (setq xpVal (arch:calc-xp-scale denom))
      (if (and vpH (> vpH 0.0) xpVal (> xpVal 0.0))
        (progn
          (setq viewH (/ (float vpH) (float xpVal)))
          (if (assoc 45 ed)
            (setq ed (subst (cons 45 viewH) (assoc 45 ed) ed))
          )
          (if (and modelCenterPt (assoc 12 ed))
            (setq ed (subst (cons 12 (list (float (car modelCenterPt)) (float (cadr modelCenterPt)))) (assoc 12 ed) ed))
          )
          (entmod ed)
        )
      )
    )
  )
)

(defun arch:create-scaled-viewport (pt1 pt2 denom modelCenterPt / vpEnt xpVal oldOs)
  (setq oldOs (getvar "OSMODE"))
  (setvar "OSMODE" 0)
  (arch:ensure-vport-layer)
  (vl-cmdf "_.mview" pt1 pt2)
  (setq vpEnt (entlast))
  (if (and vpEnt (= (cdr (assoc 0 (entget vpEnt))) "VIEWPORT"))
    (progn
      (if (not (arch:has-dcl))
        ;; GPB-CAD: set exact Model center (DXF 12) and view height (DXF 45 = vpH / xpVal) directly
        (arch:set-vp-ent-scale vpEnt denom modelCenterPt)
        (progn
          (vl-cmdf "_.mspace")
          (setq xpVal (arch:calc-xp-scale denom))
          (if modelCenterPt
            (progn
              (vl-cmdf "_.zoom" "_C" modelCenterPt "")
              (vl-cmdf "_.zoom" (strcat (rtos xpVal 2 6) "xp"))
            )
            (progn
              (vl-cmdf "_.zoom" "_extents")
              (vl-cmdf "_.zoom" (strcat (rtos xpVal 2 6) "xp"))
            )
          )
          (while (> (getvar "CMDACTIVE") 0) (vl-cmdf ""))
          (vl-cmdf "_.pspace")
        )
      )
      (vl-cmdf "_.-vports" "_lock" "_on" vpEnt "")
      (if oldOs (setvar "OSMODE" oldOs))
      vpEnt
    )
    (progn
      (if oldOs (setvar "OSMODE" oldOs))
      nil
    )
  )
)

;; Execute Layout creation/setup (shared by ALAYOUT DCL, Command-Line fallback, and M2L)
(defun arch:exec-layout-setup (layMode layName selPaper selOrient selPlotter selCtb tbPath tbScale autoFit makeVp vpMode customScale autoTurbo modelCenterPt
                               / existingLayouts idx spec wMM hMM padL padR padB padT vpPt1 vpPt2 denom
                                 isNewLay defVpSs pageOk curMM tbOk tbEnt vpEd fitSc)
  (setq *ARCH_LAST_PAPER*   selPaper)
  (setq *ARCH_LAST_ORIENT*  selOrient)
  (setq *ARCH_LAST_PLOTTER* selPlotter)
  (setq *ARCH_LAST_CTB*     selCtb)
  (setq *ARCH_LAST_SCALE*   customScale)
  (setq *ARCH_LAST_TB*      tbPath)
  (setq *ARCH_LAST_VP_MODE* vpMode)
  (setq *ARCH_LAST_AUTOFIT* autoFit)
  (arch:layout-save-cfg)

  (if (= autoTurbo "1") (arch:apply-fast-ps))

  (setq isNewLay (or (= layMode "NEW") (= (getvar "TILEMODE") 1)))
  (if isNewLay
    (progn
      (if (or (not layName) (= layName "")) (setq layName (strcat selPaper "_Layout")))
      (setq existingLayouts (layoutlist))
      (if (member layName existingLayouts)
        (progn
          (setq idx 2)
          (while (member (strcat layName "_" (itoa idx)) existingLayouts)
            (setq idx (1+ idx))
          )
          (setq layName (strcat layName "_" (itoa idx)))
        )
      )
      (vl-cmdf "_.-layout" "_N" layName)
      (vl-cmdf "_.-layout" "_S" layName)
    )
    (setq layName (getvar "CTAB"))
  )

  (if (= (getvar "TILEMODE") 1) (arch:set-tilemode 0 layName))
  (vl-catch-all-apply 'vl-cmdf (list "_.pspace"))

  ;; Erase AutoCAD/GPB-CAD's default auto-created unscaled Viewport on brand-new layouts
  ;; (Filter DXF 410 in LISP because GPB-CAD ssget does not filter by group 410)
  (if (and isNewLay (= makeVp "1"))
    (progn
      (setq defVpSs (ssget "_X" '((0 . "VIEWPORT"))))
      (if defVpSs
        (progn
          (setq idx 0)
          (while (< idx (sslength defVpSs))
            (setq tbEnt (ssname defVpSs idx))
            (setq vpEd (entget tbEnt))
            (if (and vpEd
                     (= (strcase (if (assoc 410 vpEd) (cdr (assoc 410 vpEd)) "")) (strcase layName))
                     (or (not (assoc 69 vpEd)) (> (cdr (assoc 69 vpEd)) 1)))
              (entdel tbEnt)
            )
            (setq idx (1+ idx))
          )
        )
      )
    )
  )

  ;; Apply & Verify Page Setup
  (setq pageOk (arch:apply-page-setup layName selPlotter selPaper selOrient selCtb))
  (setq curMM (arch:get-layout-paper-mm layName))
  (setq spec (arch:get-paper-spec selPaper))
  (if (= (strcase selOrient) "PORTRAIT")
    (progn (setq wMM (caddr spec)) (setq hMM (cadr spec)))
    (progn (setq wMM (cadr spec))  (setq hMM (caddr spec)))
  )

  ;; Insert Title Block (.dwg) at 0,0 (+ optional Auto-Fit to paper size)
  (setq tbOk nil fitSc nil)
  (if (and tbPath (/= tbPath ""))
    (progn
      (setq tbOk (arch:insert-titleblock-file tbPath '(0.0 0.0 0.0) (if (> (atof tbScale) 0.0) (atof tbScale) 1.0)))
      (if (and tbOk (= autoFit "1"))
        (progn
          (setq tbEnt (entlast))
          (if tbEnt (setq fitSc (arch:autofit-titleblock tbEnt wMM hMM)))
        )
      )
    )
  )

  ;; Zoom Extents & Regen so the user clearly sees the full sheet & Title Block before picking Viewport corners
  (vl-cmdf "_.zoom" "_extents")
  (vl-cmdf "_.regen")

  ;; Create Scaled & Locked Viewport (Meters -> mm)
  (if (= makeVp "1")
    (progn
      (setq vpPt1 nil vpPt2 nil)
      (if (= vpMode "PICK")
        (progn
          ;; Ensure OSNAP (Endpoint + Intersection) is ON so clicking Title Block corners snaps cleanly
          (if (or (= (getvar "OSMODE") 0) (/= (logand (getvar "OSMODE") 16384) 0))
            (setvar "OSMODE" 33)
          )
          (princ "\n👉 คลิกเลือก 2 มุมของกรอบ Viewport ภายใน Title Block (เปิด OSNAP จับมุมให้แล้ว / กด Enter เพื่อใช้กรอบล่าสุด):")
          (setq vpPt1 (getpoint "\n   มุมที่ 1 (เช่น มุมซ้ายล่างของกรอบแบบ): "))
          (if vpPt1
            (setq vpPt2 (getcorner vpPt1 "\n   มุมที่ 2 (มุมขวาบนของกรอบแบบ): "))
          )
          (if (and vpPt1 vpPt2)
            (progn
              (setq *ARCH_LAST_VP_P1* vpPt1)
              (setq *ARCH_LAST_VP_P2* vpPt2)
              (arch:layout-save-cfg)
            )
          )
        )
      )

      ;; If AUTO mode or user skipped picking, use last saved corners or paper margins
      (if (not (and vpPt1 vpPt2))
        (if (and *ARCH_LAST_VP_P1* *ARCH_LAST_VP_P2*)
          (progn
            (setq vpPt1 *ARCH_LAST_VP_P1*)
            (setq vpPt2 *ARCH_LAST_VP_P2*)
          )
          (progn
            (setq padL 15.0 padB 15.0 padT 15.0 padR (if (>= wMM 400.0) 65.0 15.0))
            (setq vpPt1 (list padL padB 0.0))
            (setq vpPt2 (list (- wMM padR) (- hMM padT) 0.0))
          )
        )
      )

      (setq denom (atof customScale))
      (if (<= denom 0.0) (setq denom 100.0))
      (arch:create-scaled-viewport vpPt1 vpPt2 denom modelCenterPt)
    )
  )

  (vl-cmdf "_.zoom" "_extents")
  (vl-cmdf "_.regen")

  (princ "\n=================================================================")
  (princ (strcat "\n 🖨️ [ArchSuite] ตั้งค่าหน้ากระดาษ [" layName "] เรียบร้อย!"))
  (princ (strcat "\n   • ขนาดกระดาษ : " selPaper " (" selOrient ") — จริง: " (rtos (car curMM) 2 1) " x " (rtos (cadr curMM) 2 1) " mm"))
  (if (not pageOk)
    (princ "\n   ⚠️ หมายเหตุ: เครื่องพิมพ์ที่เลือกอาจไม่รองรับชื่อกระดาษนี้ กรุณาตรวจสอบ Page Setup Manager")
  )
  (princ (strcat "\n   • Plot Style : " selCtb " | เครื่องพิมพ์: " selPlotter))
  (if (and tbPath (/= tbPath ""))
    (if tbOk
      (princ (strcat "\n   • Title Block: " (vl-filename-base tbPath) ".dwg"
                     (if fitSc (strcat " (Auto-Fit สเกล x" (rtos fitSc 2 3) ")") " (วางที่ 0,0 สำเร็จ)")))
      (princ (strcat "\n   ⚠️ Title Block: วางไม่สำเร็จ (" (vl-filename-base tbPath) ".dwg) — ตรวจสอบว่ากรอบอยู่ใน Model Space ของไฟล์นั้น"))
    )
  )
  (if (= makeVp "1")
    (princ (strcat "\n   • Viewport   : สเกล 1:" customScale " (หน่วย Model = " *ARCH_UNIT_NAME* ") + ล็อกแล้ว (A-VPORT)"
                   (if modelCenterPt " [จัดกึ่งกลางตรงกรอบ Model แล้ว]" "")))
  )
  (princ "\n=================================================================\n")
)

;; Shared helper: Switch to Model Space & pick 1+ frames or 2-corner window -> list of center points
(defun arch:pick-model-centers (m2lMode / ss i ent bbox minPt maxPt p1 p2 ctrPt centers)
  (if (= (getvar "TILEMODE") 0)
    (progn
      (arch:set-tilemode 1 nil)
      (princ "\n[ArchSuite] สลับมาหน้า Model Space เพื่อเลือกกรอบงาน...")
    )
  )
  (setq centers '())
  (if (= m2lMode "FRAMES")
    (progn
      (princ "\n👉 เลือกกรอบสี่เหลี่ยม (Polyline/Block) ที่ล้อมแบบในหน้า Model (เลือก 1 กรอบ หรือครอบหลายกรอบได้): ")
      (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,INSERT,LINE"))))
      (if (and ss (> (sslength ss) 0))
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i))
            (setq bbox (arch:get-ent-bbox ent))
            (if bbox
              (progn
                (setq minPt (car bbox) maxPt (cadr bbox))
                (setq ctrPt (list (* 0.5 (+ (car minPt) (car maxPt)))
                                  (* 0.5 (+ (cadr minPt) (cadr maxPt)))
                                  0.0))
                (setq centers (cons ctrPt centers))
              )
            )
            (setq i (1+ i))
          )
          (if (> (length centers) 1)
            (setq centers (arch:sort-model-frames centers))
          )
        )
      )
    )
    (progn
      (if (or (= (getvar "OSMODE") 0) (/= (logand (getvar "OSMODE") 16384) 0))
        (setvar "OSMODE" 33)
      )
      (setq p1 (getpoint "\n👉 คลิกมุมที่ 1 ของพื้นที่ในหน้า Model: "))
      (if p1 (setq p2 (getcorner p1 "\n👉 คลิกมุมที่ 2 ของพื้นที่ในหน้า Model: ")))
      (if (and p1 p2)
        (setq centers (list (list (* 0.5 (+ (car p1) (car p2)))
                                  (* 0.5 (+ (cadr p1) (cadr p2)))
                                  0.0)))
      )
    )
  )
  centers
)

;; Friendly CLI Title Block picker: shows numbered .dwg files from Title Block / last-used folder,
;; plus Enter (Last), B (Finder/Explorer dialog via getfiled), and N (None).
(defun arch:pick-titleblock-cli (curPath / dirs d files f full candList idx ans up num picked startDir)
  (setq dirs '())
  (if (and curPath (/= curPath "") (vl-filename-directory curPath))
    (setq dirs (append dirs (list (vl-filename-directory curPath))))
  )
  (if *ARCH_LIB_ROOT*
    (setq dirs (append dirs (list
      (strcat *ARCH_LIB_ROOT* "/TitleBlocks")
      (strcat *ARCH_LIB_ROOT* "/TitleBlock")
      (strcat *ARCH_LIB_ROOT* "/Title_Block")
      (strcat *ARCH_LIB_ROOT* "/00_TitleBlock")
    )))
  )
  (if *ARCH_ROOT*
    (setq dirs (append dirs (list (strcat *ARCH_ROOT* "/TitleBlocks") (strcat *ARCH_ROOT* "/TitleBlock"))))
  )
  (setq candList '())
  (if (and curPath (/= curPath "") (findfile curPath))
    (setq candList (list curPath))
  )
  (foreach d dirs
    (if (and d (vl-file-directory-p d))
      (progn
        (setq files (vl-directory-files d "*.dwg" 1))
        (if files
          (foreach f (vl-sort files '<)
            (setq full (strcat d "/" f))
            (if (not (member full candList))
              (setq candList (append candList (list full)))
            )
          )
        )
      )
    )
  )
  (setq startDir
    (cond
      ((and curPath (/= curPath "") (vl-filename-directory curPath)) (strcat (vl-filename-directory curPath) "/"))
      ((and *ARCH_LIB_ROOT* (vl-file-directory-p *ARCH_LIB_ROOT*)) (strcat *ARCH_LIB_ROOT* "/"))
      (t "")
    )
  )
  (princ "\n========== [4) เลือก Title Block (.dwg)] ==========")
  (setq idx 1)
  (foreach f candList
    (princ (strcat "\n  " (itoa idx) ") " (vl-filename-base f)
                   (if (and curPath (= f curPath)) "  [ล่าสุด]" "")))
    (setq idx (1+ idx))
  )
  (princ "\n  B) เปิดหน้าต่าง Finder/Explorer เลือกไฟล์อื่น...")
  (princ "\n  N) ไม่ใส่ Title Block")
  (princ "\n===================================================")
  (setq ans (getstring (strcat "\nพิมพ์หมายเลข [1-" (itoa (max 1 (length candList))) "] / B=เลือกไฟล์ / N=ไม่ใส่ <"
                               (if (and curPath (/= curPath "")) (vl-filename-base curPath) "B") ">: ")))
  (if (not ans) (setq ans ""))
  (setq up (strcase (vl-string-trim " \t" ans)))
  (cond
    ((= up "")
     (if (and curPath (/= curPath ""))
       curPath
       (progn
         (setq picked (getfiled "เลือกไฟล์ Title Block (.dwg)" startDir "dwg" 8))
         (if picked picked "")
       )
     )
    )
    ((or (= up "N") (= up "NONE") (= up "0"))
     ""
    )
    ((or (= up "B") (= up "BROWSE"))
     (setq picked (getfiled "เลือกไฟล์ Title Block (.dwg)" startDir "dwg" 8))
     (if picked picked "")
    )
    (t
     (setq num (atoi up))
     (if (and (>= num 1) (<= num (length candList)))
       (nth (1- num) candList)
       (if (findfile ans) ans (if (and curPath (/= curPath "")) curPath ""))
     )
    )
  )
)

(defun c:ALAYOUT (/ dclFile dclId dlgStatus
                    paperList orientList plotterList ctbList scaleList
                    selPaper selOrient selPlotter selCtb selScale customScale
                    layMode layName tbPath tbScale autoFit makeVp vpMode m2lMode autoTurbo
                    newName ctbDir centers total idx sheetName curVpMode)
  (arch:init-env)
  (princ "\n[ArchSuite] กำลังเปิดหน้าต่างตั้งค่าหน้ากระดาษ & พิมพ์งาน (ALAYOUT)...")

  (setq dclFile
    (cond
      ((findfile "ArchSuite_Toolbar.dcl"))
      ((and *ARCH_ROOT* (findfile (strcat *ARCH_ROOT* "/ArchSuite_Toolbar.dcl"))))
      (t nil)
    )
  )

  ;; Dynamically scan real Plotters (.pc3) & Plot Styles (.ctb/.stb) from AutoCAD
  (setq paperList   '("A3" "A2" "A1" "A4" "A0"))
  (setq orientList  '("Landscape" "Portrait"))
  (setq plotterList (arch:scan-plotters))
  (setq ctbList     (arch:scan-plotstyles))
  (setq scaleList   '("1:50" "1:75" "1:100" "1:150" "1:200" "1:250" "1:500" "1:25" "1:20" "Custom"))

  (setq selPaper   (if (member *ARCH_LAST_PAPER* paperList) *ARCH_LAST_PAPER* "A3"))
  (setq selOrient  (if (member *ARCH_LAST_ORIENT* orientList) *ARCH_LAST_ORIENT* "Landscape"))
  (setq selPlotter (if (member *ARCH_LAST_PLOTTER* plotterList) *ARCH_LAST_PLOTTER* (car plotterList)))
  (setq selCtb     (if (/= *ARCH_LAST_CTB* "") *ARCH_LAST_CTB* (car ctbList)))
  (if (not (member selCtb ctbList)) (setq ctbList (cons selCtb ctbList)))
  (setq selScale   (if (member (strcat "1:" *ARCH_LAST_SCALE*) scaleList)
                     (strcat "1:" *ARCH_LAST_SCALE*)
                     "1:100"))
  (setq customScale (if (and *ARCH_LAST_SCALE* (/= *ARCH_LAST_SCALE* "")) *ARCH_LAST_SCALE* "100"))
  (setq layMode    (if (= (getvar "TILEMODE") 1) "NEW" "CURRENT"))
  (setq layName    (strcat selPaper "_Layout"))
  (setq tbPath     *ARCH_LAST_TB*)
  (setq tbScale    "1.0")
  (setq autoFit    (if (and *ARCH_LAST_AUTOFIT* (/= *ARCH_LAST_AUTOFIT* "")) *ARCH_LAST_AUTOFIT* "0"))
  (setq makeVp     "1")
  (setq vpMode     (if (and *ARCH_LAST_VP_MODE* (/= *ARCH_LAST_VP_MODE* "")) *ARCH_LAST_VP_MODE*
                     (if (and *ARCH_LAST_VP_P1* *ARCH_LAST_VP_P2*) "AUTO" "PICK")))
  (setq m2lMode    (if (and *ARCH_LAST_M2L_MODE* (/= *ARCH_LAST_M2L_MODE* "")) *ARCH_LAST_M2L_MODE* "FRAMES"))
  (setq autoTurbo  "1")

  (setq dclId (if (and (arch:has-dcl) dclFile (findfile dclFile)) (load_dialog dclFile) -1))

  (if (and dclId (>= dclId 0))
    (progn
      (defun arch:dlg-init ()
        (start_list "pop_paper")
        (mapcar 'add_list '("A3 (420 x 297 mm) - ใช้ประจำ"
                            "A2 (594 x 420 mm) - ใช้ประจำ"
                            "A1 (841 x 594 mm)"
                            "A4 (297 x 210 mm)"
                            "A0 (1189 x 841 mm)"))
        (end_list)
        (set_tile "pop_paper" (itoa (arch:list-index selPaper paperList)))

        (start_list "pop_orient")
        (mapcar 'add_list '("แนวนอน (Landscape)" "แนวตั้ง (Portrait)"))
        (end_list)
        (set_tile "pop_orient" (itoa (arch:list-index selOrient orientList)))

        (start_list "pop_plotter")
        (mapcar 'add_list plotterList)
        (end_list)
        (set_tile "pop_plotter" (itoa (arch:list-index selPlotter plotterList)))

        (start_list "pop_ctb")
        (mapcar 'add_list ctbList)
        (end_list)
        (set_tile "pop_ctb" (itoa (arch:list-index selCtb ctbList)))
        (set_tile "edt_ctb" selCtb)

        (start_list "pop_scale")
        (mapcar 'add_list scaleList)
        (end_list)
        (set_tile "pop_scale" (itoa (arch:list-index selScale scaleList)))
        (set_tile "edt_scale" customScale)
        (mode_tile "edt_scale" (if (= selScale "Custom") 0 1))

        (set_tile "rad_new" (if (= layMode "NEW") "1" "0"))
        (set_tile "rad_cur" (if (= layMode "CURRENT") "1" "0"))
        (set_tile "edt_layname" layName)
        (mode_tile "edt_layname" (if (= layMode "NEW") 0 1))

        (set_tile "edt_tb" (if (and tbPath (/= tbPath "")) tbPath "(ยังไม่ได้เลือกไฟล์ Title Block)"))
        (set_tile "edt_tbscale" tbScale)
        (set_tile "tog_autofit" autoFit)
        (set_tile "tog_vp" makeVp)
        (set_tile "rad_m2l_frames" (if (= m2lMode "FRAMES") "1" "0"))
        (set_tile "rad_m2l_win"    (if (= m2lMode "WINDOW") "1" "0"))
        (set_tile "rad_m2l_none"   (if (= m2lMode "NONE")   "1" "0"))
        (set_tile "rad_vp_pick" (if (= vpMode "PICK") "1" "0"))
        (set_tile "rad_vp_auto" (if (= vpMode "AUTO") "1" "0"))
        (set_tile "tog_turbo" autoTurbo)
      )

      ;; Loop: 2 = Browse Title Block, 3 = Browse CTB, 1 = OK, 0 = Cancel
      (setq dlgStatus 2)
      (while (or (= dlgStatus 2) (= dlgStatus 3))
        (if (new_dialog "arch_layout_dlg" dclId)
          (progn
            (arch:dlg-init)
            (action_tile "pop_paper" "(setq selPaper (nth (atoi $value) paperList)) (if (= layMode \"NEW\") (progn (setq layName (strcat selPaper \"_Layout\")) (set_tile \"edt_layname\" layName)))")
            (action_tile "pop_orient" "(setq selOrient (nth (atoi $value) orientList))")
            (action_tile "pop_plotter" "(setq selPlotter (nth (atoi $value) plotterList))")
            (action_tile "pop_ctb" "(setq selCtb (nth (atoi $value) ctbList)) (set_tile \"edt_ctb\" selCtb)")
            (action_tile "edt_ctb" "(setq selCtb $value)")
            (action_tile "pop_scale" "(setq selScale (nth (atoi $value) scaleList)) (if (= selScale \"Custom\") (mode_tile \"edt_scale\" 0) (progn (setq customScale (substr selScale 3)) (set_tile \"edt_scale\" customScale) (mode_tile \"edt_scale\" 1)))")
            (action_tile "edt_scale" "(setq customScale $value)")
            (action_tile "rad_new" "(setq layMode \"NEW\") (mode_tile \"edt_layname\" 0)")
            (action_tile "rad_cur" "(setq layMode \"CURRENT\") (mode_tile \"edt_layname\" 1)")
            (action_tile "edt_layname" "(setq layName $value)")
            (action_tile "edt_tbscale" "(setq tbScale $value)")
            (action_tile "tog_autofit" "(setq autoFit $value)")
            (action_tile "tog_vp" "(setq makeVp $value)")
            (action_tile "rad_m2l_frames" "(setq m2lMode \"FRAMES\")")
            (action_tile "rad_m2l_win"    "(setq m2lMode \"WINDOW\")")
            (action_tile "rad_m2l_none"   "(setq m2lMode \"NONE\")")
            (action_tile "rad_vp_pick" "(setq vpMode \"PICK\")")
            (action_tile "rad_vp_auto" "(setq vpMode \"AUTO\")")
            (action_tile "tog_turbo" "(setq autoTurbo $value)")
            (action_tile "btn_browse_tb" "(setq layName (get_tile \"edt_layname\") selCtb (get_tile \"edt_ctb\") customScale (get_tile \"edt_scale\") tbScale (get_tile \"edt_tbscale\") autoFit (get_tile \"tog_autofit\") makeVp (get_tile \"tog_vp\") autoTurbo (get_tile \"tog_turbo\")) (done_dialog 2)")
            (action_tile "btn_browse_ctb" "(setq layName (get_tile \"edt_layname\") customScale (get_tile \"edt_scale\") tbScale (get_tile \"edt_tbscale\") autoFit (get_tile \"tog_autofit\") makeVp (get_tile \"tog_vp\") autoTurbo (get_tile \"tog_turbo\")) (done_dialog 3)")
            (action_tile "btn_clear_tb" "(setq tbPath \"\") (set_tile \"edt_tb\" \"(ไม่แทรก Title Block)\")")
            (action_tile "accept" "(setq layName (get_tile \"edt_layname\") selCtb (get_tile \"edt_ctb\") customScale (get_tile \"edt_scale\") tbScale (get_tile \"edt_tbscale\") autoFit (get_tile \"tog_autofit\") makeVp (get_tile \"tog_vp\") autoTurbo (get_tile \"tog_turbo\")) (done_dialog 1)")
            (action_tile "cancel" "(done_dialog 0)")

            (setq dlgStatus (start_dialog))
            (cond
              ((= dlgStatus 2)
               (setq newName
                 (getfiled "เลือกไฟล์ Title Block (.dwg)"
                           (if (and tbPath (/= tbPath "") (vl-filename-directory tbPath))
                             (strcat (vl-filename-directory tbPath) "/")
                             (strcat *ARCH_LIB_ROOT* "/")
                           )
                           "dwg" 8))
               (if newName (setq tbPath newName))
              )
              ((= dlgStatus 3)
               (setq ctbDir (car (arch:split-env-paths (getenv "PrinterStyleSheetDir"))))
               (setq newName
                 (getfiled "เลือกไฟล์ Plot Style (.ctb)"
                           (if (and ctbDir (vl-file-directory-p ctbDir))
                             (strcat ctbDir "/")
                             (strcat *ARCH_ROOT* "/")
                           )
                           "ctb" 8))
               (if newName
                 (progn
                   (setq selCtb (strcat (vl-filename-base newName) ".ctb"))
                   (if (not (member selCtb ctbList)) (setq ctbList (cons selCtb ctbList)))
                 )
               )
              )
            )
          )
          (progn
            (princ "\n[ArchSuite] ไม่สามารถเปิดหน้าต่าง DCL ได้ สลับมาใช้โหมด Command Line:")
            (setq dlgStatus -1)
          )
        )
      )
      (unload_dialog dclId)
    )
    (setq dlgStatus -1)
  )

  ;; GPB-CAD / Command-Line mode (when DCL is unavailable)
  (if (= dlgStatus -1)
    (progn
      (initget "New Current")
      (setq newName (getkword "\n0) สร้างหน้า Layout ใหม่ หรือใช้หน้าปัจจุบัน? [New/Current] <New>: "))
      (if (= newName "Current") (setq layMode "CURRENT") (setq layMode "NEW"))

      (initget "A3 A2 A1 A4 A0")
      (setq newName (getkword (strcat "\n1) เลือกขนาดกระดาษ [A3/A2/A1/A4/A0] <" selPaper ">: ")))
      (if newName (setq selPaper newName))
      (setq layName (strcat selPaper "_Layout"))

      (initget "Landscape Portrait")
      (setq newName (getkword (strcat "\n2) แนวกระดาษ [Landscape/Portrait] <" selOrient ">: ")))
      (if newName (setq selOrient newName))

      (initget "25 50 75 100 150 200 250 500 Custom")
      (setq newName (getkword (strcat "\n3) เลือกสเกล Viewport 1:N [25/50/75/100/150/200/250/500/Custom] <" customScale ">: ")))
      (cond
        ((= newName "Custom")
         (setq newName (getreal (strcat "\n   ระบุเลขสเกล N (เช่น 125 สำหรับ 1:125) <" customScale ">: ")))
         (if (and newName (> newName 0.0)) (setq customScale (rtos newName 2 2)))
        )
        (newName (setq customScale newName))
      )

      ;; 4) Title Block: scan known Title Block folders + last used folder, show numbered list + Browse (Finder/Explorer)
      (setq tbPath (arch:pick-titleblock-cli tbPath))
      (if (and tbPath (/= tbPath ""))
        (progn
          (initget "Yes No")
          (setq newName (getkword "\n   Auto-Fit Title Block ให้พอดีกระดาษ? (เลือก No ถ้าไฟล์กรอบขนาด 1:1 อยู่แล้ว) [Yes/No] <No>: "))
          (if (= newName "Yes") (setq autoFit "1") (setq autoFit "0"))
        )
      )

      (initget "Pick Auto")
      (setq newName (getkword (strcat "\n5) ตำแหน่งกรอบ Viewport [Pick/Auto] <" (if (= vpMode "AUTO") "Auto" "Pick") ">: ")))
      (if (= newName "Pick") (setq vpMode "PICK"))
      (if (= newName "Auto") (setq vpMode "AUTO"))

      (setq dlgStatus 1)
    )
  )

  (if (= dlgStatus 1)
    (progn
      (setq *ARCH_LAST_M2L_MODE* m2lMode)
      (if (and (= makeVp "1") (or (= m2lMode "FRAMES") (= m2lMode "WINDOW")))
        ;; Unified M2L flow: Pick frame(s)/window in Model Space, then create all Layout(s) immediately!
        (progn
          (setq centers (arch:pick-model-centers m2lMode))
          (if (> (length centers) 0)
            (progn
              (setq total (length centers) idx 1)
              (princ (strcat "\n✅ พบกรอบงานที่เลือก " (itoa total) " แผ่น — กำลังสร้างหน้า Layout..."))
              (foreach ctrPt centers
                (setq sheetName
                  (if (= total 1)
                    layName
                    (strcat layName "_" (if (< idx 10) (strcat "0" (itoa idx)) (itoa idx)))
                  )
                )
                ;; If picking Title Block corners, only pick on Sheet 1, then reuse automatically for Sheets 2..N
                (setq curVpMode (if (and (= idx 1) (= vpMode "PICK")) "PICK" "AUTO"))
                (arch:exec-layout-setup
                  (if (> total 1) "NEW" layMode)
                  sheetName selPaper selOrient selPlotter selCtb
                  tbPath tbScale autoFit makeVp curVpMode customScale autoTurbo ctrPt
                )
                (setq idx (1+ idx))
              )
              (if (> total 1)
                (princ (strcat "\n🎉 [ArchSuite] สร้างหน้า Paper Space ครบทั้ง " (itoa total) " แผ่นเรียบร้อยแล้ว!\n"))
              )
            )
            (princ "\n[ArchSuite] ยกเลิก — ไม่ได้เลือกกรอบหรือพื้นที่ในหน้า Model")
          )
        )
        ;; Standard single Layout flow (no Model Space pick)
        (arch:exec-layout-setup layMode layName selPaper selOrient selPlotter selCtb tbPath tbScale autoFit makeVp vpMode customScale autoTurbo nil)
      )
    )
    (princ "\n[ArchSuite] ยกเลิกการตั้งค่าหน้ากระดาษ")
  )

  (arch:restore-env)
  (princ)
)
(defun c:PSETUP () (c:ALAYOUT))
(defun c:NEWLAYOUT () (c:ALAYOUT))

;;; --------------------------------------------------------------------------
;;; M2L / MODEL2LAYOUT — Pick Frame(s) or Window in Model Space -> Centered Layout(s)!
;;; Supports single frame OR multi-frame Batch Layout creation in one command
;;; --------------------------------------------------------------------------
(defun arch:sort-model-frames (frameList / )
  ;; Sort top-to-bottom (higher Y first, 5m row tolerance), then left-to-right (smaller X first)
  (vl-sort frameList
    (function
      (lambda (a b / ya yb xa xb)
        (setq xa (car a) ya (cadr a) xb (car b) yb (cadr b))
        (if (> (abs (- ya yb)) 5.0)
          (> ya yb)
          (< xa xb)
        )
      )
    )
  )
)

(defun c:M2L (/ pickMode ss i ent bbox minPt maxPt p1 p2 ctrPt centers
                selPaper selOrient selPlotter selCtb scaleOpt denom customScale
                baseName sheetName total idx useVpMode)
  (arch:init-env)

  ;; Switch to Model Space automatically so user can pick plan frame(s)
  (if (= (getvar "TILEMODE") 0)
    (progn
      (arch:set-tilemode 1 nil)
      (princ "\n[ArchSuite M2L] สลับมาหน้า Model Space เพื่อเลือกกรอบแบบ...")
    )
  )

  (princ "\n=================================================================")
  (princ "\n 🎯 [ArchSuite M2L] ส่งกรอบงานจาก Model Space -> Paper Space ตรงเป๊ะ!")
  (princ "\n=================================================================")

  (initget "Frames Window")
  (setq pickMode (getkword "\nเลือกวิธีระบุกรอบในหน้า Model [Frames(เลือกกรอบสี่เหลี่ยม/หลายแผ่น)/Window(คลิก 2 มุม)] <Frames>: "))
  (if (not pickMode) (setq pickMode "Frames"))

  (setq centers '())
  (if (= pickMode "Frames")
    (progn
      (princ "\n👉 เลือกกรอบสี่เหลี่ยม (Polyline/Block) ที่ล้อมแบบในหน้า Model (เลือก 1 กรอบ หรือครอบหลายกรอบได้): ")
      (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,INSERT,LINE"))))
      (if (and ss (> (sslength ss) 0))
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i))
            (setq bbox (arch:get-ent-bbox ent))
            (if bbox
              (progn
                (setq minPt (car bbox) maxPt (cadr bbox))
                (setq ctrPt (list (* 0.5 (+ (car minPt) (car maxPt)))
                                  (* 0.5 (+ (cadr minPt) (cadr maxPt)))
                                  0.0))
                (setq centers (cons ctrPt centers))
              )
            )
            (setq i (1+ i))
          )
          (if (> (length centers) 1)
            (setq centers (arch:sort-model-frames centers))
          )
        )
      )
    )
    (progn
      ;; Ensure OSNAP is ON when picking Window corners in Model Space
      (if (or (= (getvar "OSMODE") 0) (/= (logand (getvar "OSMODE") 16384) 0))
        (setvar "OSMODE" 33)
      )
      (setq p1 (getpoint "\n👉 คลิกมุมที่ 1 ของพื้นที่ในหน้า Model: "))
      (if p1 (setq p2 (getcorner p1 "\n👉 คลิกมุมที่ 2 ของพื้นที่ในหน้า Model: ")))
      (if (and p1 p2)
        (setq centers (list (list (* 0.5 (+ (car p1) (car p2)))
                                  (* 0.5 (+ (cadr p1) (cadr p2)))
                                  0.0)))
      )
    )
  )

  (if (= (length centers) 0)
    (progn
      (princ "\n[ArchSuite M2L] ยกเลิก — ไม่พบกรอบหรือพื้นที่ที่เลือก")
      (arch:restore-env)
      (exit)
    )
  )

  (setq total (length centers))
  (princ (strcat "\n✅ พบพื้นที่ที่เลือกทั้งหมด " (itoa total) " แผ่น!"))

  ;; Quick confirmation of Paper, Scale & Base Layout Name (defaults to last saved config!)
  (initget "A3 A2 A1 A4 A0")
  (setq selPaper (getkword (strcat "\nขนาดกระดาษ [A3/A2/A1/A4/A0] <" *ARCH_LAST_PAPER* ">: ")))
  (if (not selPaper) (setq selPaper *ARCH_LAST_PAPER*))

  (initget "20 25 50 75 100 150 200 250 500 Custom")
  (setq scaleOpt (getkword (strcat "\nมาตราส่วน 1:N [20/25/50/75/100/150/200/250/500/Custom] (Model=" *ARCH_UNIT_NAME* ") <" *ARCH_LAST_SCALE* ">: ")))
  (if (not scaleOpt) (setq scaleOpt *ARCH_LAST_SCALE*))
  (if (= scaleOpt "Custom")
    (progn
      (initget 7)
      (setq denom (getreal "\nระบุตัวเลขสเกล 1:N (เช่น 125): "))
      (setq customScale (rtos denom 2 0))
    )
    (setq customScale scaleOpt)
  )

  (setq baseName (getstring T (strcat "\nชื่อหน้า Layout ตั้งต้น <" selPaper "_Sheet>: ")))
  (if (or (not baseName) (= baseName "")) (setq baseName (strcat selPaper "_Sheet")))

  (setq selOrient  (if (and *ARCH_LAST_ORIENT*  (/= *ARCH_LAST_ORIENT* ""))  *ARCH_LAST_ORIENT*  "Landscape"))
  (setq selPlotter (if (and *ARCH_LAST_PLOTTER* (/= *ARCH_LAST_PLOTTER* "")) *ARCH_LAST_PLOTTER* "DWG To PDF.pc3"))
  (setq selCtb     (if (and *ARCH_LAST_CTB*     (/= *ARCH_LAST_CTB* ""))     *ARCH_LAST_CTB*     "monochrome.ctb"))

  ;; Generate each Layout sheet centered on its exact Model Space frame!
  (setq idx 1)
  (foreach ctrPt centers
    (setq sheetName
      (if (= total 1)
        baseName
        (strcat baseName "_" (if (< idx 10) (strcat "0" (itoa idx)) (itoa idx)))
      )
    )
    ;; Use saved 2-corner Viewport box automatically if available; otherwise pick once on Sheet 1
    (setq useVpMode (if (and *ARCH_LAST_VP_P1* *ARCH_LAST_VP_P2*) "AUTO" "PICK"))
    (arch:exec-layout-setup
      "NEW" sheetName selPaper selOrient selPlotter selCtb
      *ARCH_LAST_TB* "1.0" *ARCH_LAST_AUTOFIT*
      "1" useVpMode customScale "1" ctrPt
    )
    (setq idx (1+ idx))
  )

  (princ "\n=================================================================")
  (princ (strcat "\n 🎉 [ArchSuite M2L] สร้างหน้า Paper Space ตรงกรอบ Model สำเร็จครบ " (itoa total) " แผ่น!"))
  (princ "\n   • ทุกแผ่นตั้งสเกล 1:" ) (princ customScale) (princ " + จัดกึ่งกลางตรงกรอบ + ล็อก Viewport แล้ว")
  (princ "\n=================================================================\n")
  (arch:restore-env)
  (princ)
)
(defun c:MODEL2LAYOUT () (c:M2L))

(defun c:ATB (/ tbFile insPt sc)
  (arch:init-env)
  (if (= (getvar "TILEMODE") 1)
    (princ "\n💡 [ArchSuite] แนะนำ: ตอนนี้คุณอยู่ใน Model Space (คำสั่งนี้เหมาะกับ Paper Space)")
  )
  (setq tbFile
    (getfiled "เลือกไฟล์ Title Block (.dwg)"
              (if (and *ARCH_LAST_TB* (/= *ARCH_LAST_TB* "") (vl-filename-directory *ARCH_LAST_TB*))
                (strcat (vl-filename-directory *ARCH_LAST_TB*) "/")
                (strcat *ARCH_LIB_ROOT* "/")
              )
              "dwg" 8))
  (if (and tbFile (findfile tbFile))
    (progn
      (setq *ARCH_LAST_TB* tbFile)
      (arch:layout-save-cfg)
      (setq insPt (getpoint "\nคลิกจุดวาง Title Block (กด Enter เพื่อวางที่มุมกระดาษ 0,0): "))
      (if (not insPt) (setq insPt '(0.0 0.0 0.0)))
      (initget 6)
      (setq sc (getreal "\nสเกลของ Title Block <1.0>: "))
      (if (not sc) (setq sc 1.0))
      (arch:insert-titleblock-file tbFile insPt sc)
      (vl-cmdf "_.zoom" "_extents")
      (princ (strcat "\n[ArchSuite] วาง Title Block [" (vl-filename-base tbFile) ".dwg] สำเร็จ!"))
    )
    (princ "\n[ArchSuite] ยกเลิกการเลือกไฟล์ Title Block")
  )
  (arch:restore-env)
  (princ)
)
(defun c:INSERTTB () (c:ATB))

(defun c:VPSCALE (/ ent ed scaleOpt denom xpVal)
  (arch:init-env)
  (if (= (getvar "TILEMODE") 1)
    (progn
      (princ "\n[ArchSuite Error] คำสั่ง VPSCALE ใช้ได้เฉพาะในโหมด Paper Space (Layout) เท่านั้น")
      (arch:restore-env)
      (exit)
    )
  )
  (vl-catch-all-apply 'vl-cmdf (list "_.pspace"))
  (setq ent (car (entsel "\nคลิกเลือกกรอบ Viewport ที่ต้องการตั้งสเกล: ")))
  (if (and ent (= (cdr (assoc 0 (entget ent))) "VIEWPORT"))
    (progn
      (initget "20 25 50 75 100 150 200 250 500 Custom")
      (setq scaleOpt (getkword (strcat "\nเลือกสเกล [20/25/50/75/100/150/200/250/500/Custom] (Model=" *ARCH_UNIT_NAME* ") <" *ARCH_LAST_SCALE* ">: ")))
      (if (not scaleOpt) (setq scaleOpt *ARCH_LAST_SCALE*))
      (if (= scaleOpt "Custom")
        (progn
          (initget 7)
          (setq denom (getreal "\nระบุตัวเลขสเกล 1:N (เช่น พิมพ์ 125 สำหรับ 1:125): "))
        )
        (setq denom (atof scaleOpt))
      )
      (if (and denom (> denom 0.0))
        (progn
          (setq *ARCH_LAST_SCALE* (rtos denom 2 0))
          (arch:layout-save-cfg)
          (vl-cmdf "_.-vports" "_lock" "_off" ent "")
          (setq xpVal (arch:calc-xp-scale denom))
          (if (not (arch:has-dcl))
            (arch:set-vp-ent-scale ent denom nil)
            (progn
              (vl-cmdf "_.mspace")
              (setq ed (entget ent))
              (if (assoc 69 ed) (arch:safe-setvar "CVPORT" (cdr (assoc 69 ed))))
              (vl-cmdf "_.zoom" (strcat (rtos xpVal 2 6) "xp"))
              (vl-cmdf "_.pspace")
            )
          )
          (vl-cmdf "_.-vports" "_lock" "_on" ent "")
          (princ (strcat "\n[ArchSuite] ตั้งสเกล Viewport เป็น 1:" (rtos denom 2 0) " (XP=" (rtos xpVal 2 4) ") และล็อก Viewport เรียบร้อยแล้ว!"))
        )
        (princ "\n[ArchSuite Error] ค่าสเกลไม่ถูกต้อง")
      )
    )
    (princ "\n[ArchSuite Error] วัตถุที่เลือกไม่ใช่ Viewport")
  )
  (arch:restore-env)
  (princ)
)
(defun c:VPS () (c:VPSCALE))

(defun arch:lock-current-vps (lockFlag / ss ctab i ent ed cnt)
  (setq ctab (strcase (getvar "CTAB")) cnt 0)
  (setq ss (ssget "_X" '((0 . "VIEWPORT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i) ed (entget ent))
        (if (and ed
                 (= (strcase (if (assoc 410 ed) (cdr (assoc 410 ed)) "")) ctab)
                 (or (not (assoc 69 ed)) (> (cdr (assoc 69 ed)) 1)))
          (progn
            (vl-cmdf "_.-vports" "_lock" lockFlag ent "")
            (setq cnt (1+ cnt))
          )
        )
        (setq i (1+ i))
      )
    )
  )
  cnt
)

(defun c:VPLOCK (/ cnt)
  (arch:init-env)
  (if (= (getvar "TILEMODE") 1)
    (princ "\n[ArchSuite] กรุณาสลับไปที่หน้า Layout (Paper Space) ก่อน")
    (progn
      (vl-catch-all-apply 'vl-cmdf (list "_.pspace"))
      (setq cnt (arch:lock-current-vps "_on"))
      (if (> cnt 0)
        (princ (strcat "\n🔒 [ArchSuite] ล็อก Viewport ทั้งหมดในหน้านี้แล้ว (" (itoa cnt) " กรอบ)"))
        (princ "\n[ArchSuite] ไม่พบ Viewport ในหน้านี้")
      )
    )
  )
  (arch:restore-env)
  (princ)
)

(defun c:VPUNLOCK (/ cnt)
  (arch:init-env)
  (if (= (getvar "TILEMODE") 1)
    (princ "\n[ArchSuite] กรุณาสลับไปที่หน้า Layout (Paper Space) ก่อน")
    (progn
      (vl-catch-all-apply 'vl-cmdf (list "_.pspace"))
      (setq cnt (arch:lock-current-vps "_off"))
      (if (> cnt 0)
        (princ (strcat "\n🔓 [ArchSuite] ปลดล็อก Viewport ทั้งหมดในหน้านี้แล้ว (" (itoa cnt) " กรอบ)"))
        (princ "\n[ArchSuite] ไม่พบ Viewport ในหน้านี้")
      )
    )
  )
  (arch:restore-env)
  (princ)
)

(princ "\n====================================================================")
(princ "\n [ArchSuite 2024 for GPB-CAD / Mac] คลังบล็อกสถาปัตย์ & องค์ประกอบพร้อมใช้งาน 100%!")
(princ (strcat "\n 📁 Root Path: " *ARCH_ROOT*))
(princ (strcat "\n 📚 Library  : " *ARCH_LIB_ROOT*))
(princ "\n 🎯 คีย์ลัดเปิดแผงปุ่มกด : 'AS' หรือ 'AA' หรือ 'ABAR' หรือ 'ARCH'")
(princ "\n 👉 หมวดอาคาร           : 1 (ประตู), 2 (หน้าต่าง), 3 (เสา), 4 (เฟอร์นิเจอร์), 5 (Tag)")
(princ "\n 👉 หมวดแวดล้อม         : 6 (คน), 7 (ต้นไม้), 8 (รถ), 9 (สัตว์), 0 (ทั่วไป)")
(princ "\n 🖨️ จัดหน้ากระดาษ/พิมพ์ : ALAYOUT (ตั้งหน้ากระดาษ), M2L (ส่งกรอบ Model->Layout), ATB (Title Block), VPS (สเกล VP)")
(princ "\n ⚡ เร่งความเร็ว Layout   : FASTPS (โหมด Turbo), CLEANPS (ล้างขยะไฟล์), FIXGRIP (แก้จับเส้นค้าง), VPLOCK/VPUNLOCK")
(princ "\n====================================================================\n")
(princ)
