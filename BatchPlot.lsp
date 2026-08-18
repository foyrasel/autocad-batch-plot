;;; ===========================================================================
;;; BatchPlot.lsp  -  Pick several Model-space windows in ONE command, turn
;;; each into a sheet, then open AutoCAD's native PUBLISH dialog to output
;;; them (PDF or printer) - the same batch experience as plotting layouts.
;;; ---------------------------------------------------------------------------
;;; Centring is GEOMETRIC: each sheet's viewport is sized from MVIEW "Fit" (the
;;; real printable paper, any units), reshaped to the window's aspect ratio,
;;; and physically centred in the printable area; the layout is plotted 1:1.
;;; So the window lands centred without depending on "Center the plot".
;;; ---------------------------------------------------------------------------
;;;   1. BATCHPLOT  -> dialog (plotter, paper, plot style, orientation)
;;;   2. Pick window corners.  ENTER to finish.
;;;   3. PUBLISH dialog opens with one sheet per window (BP-WIN-1, ...).
;;;        PDF   : Publish to = PDF  -> one combined multi-sheet PDF.
;;;        Print : Publish to = Plotter named in page setup.
;;;   4. Afterwards, choose whether to delete the temporary sheets.
;;;   BATCHPLOTCLEAN removes the temporary sheets any time.
;;; ===========================================================================

(vl-load-com)

(or *bp-device* (setq *bp-device* nil))
(or *bp-paper*  (setq *bp-paper*  nil))
(or *bp-style*  (setq *bp-style*  "monochrome.ctb"))
(or *bp-orient* (setq *bp-orient* "portrait"))
(or *bp-styles* (setq *bp-styles* "1"))
(or *bp-lwt*    (setq *bp-lwt*    "1"))
(setq *bp-prefix* "BP-WIN-")

;;; ---------------------------------------------------------------------------
;;; helpers
;;; ---------------------------------------------------------------------------
(defun bp:get-doc () (vla-get-ActiveDocument (vlax-get-acad-object)))
(defun bp:model   () (vla-Item (vla-get-Layouts (bp:get-doc)) "Model"))
(defun bp:nth (n lst) (if (and lst (>= n 0) (< n (length lst))) (nth n lst) nil))

(defun bp:arr->list (a / l)
  (cond
    ((= (type a) 'safearray) (setq l (vlax-safearray->list a)))
    ((= (type a) 'variant)   (setq l (vlax-safearray->list (vlax-variant-value a))))
    ((listp a)               (setq l a))
    (t                       (setq l '())))
  (vl-sort (vl-remove nil l) '(lambda (x y) (< (strcase x) (strcase y)))))

(defun bp:fill-list (key lst sel / i idx)
  (start_list key) (mapcar 'add_list lst) (end_list)
  (setq i 0 idx 0)
  (foreach s lst (if (and sel (= (strcase s) (strcase sel))) (setq idx i)) (setq i (1+ i)))
  (set_tile key (itoa idx))
  idx)

(defun bp:device-list () (bp:arr->list (vla-GetPlotDeviceNames (bp:model))))
(defun bp:style-list  () (cons "(none)" (bp:arr->list (vla-GetPlotStyleTableNames (bp:model)))))
(defun bp:paper-list (device / lay res)
  (setq lay (bp:model))
  (setq res (vl-catch-all-apply
    '(lambda () (vla-put-ConfigName lay device) (vla-RefreshPlotDeviceInfo lay)
                (bp:arr->list (vla-GetCanonicalMediaNames lay)))))
  (if (vl-catch-all-error-p res) '() res))

(defun bp:ensure-noplot ( / lays lyr)
  (setq lays (vla-get-Layers (bp:get-doc)))
  (if (vl-catch-all-error-p
        (vl-catch-all-apply '(lambda () (setq lyr (vla-Item lays "BP-NOPLOT")))))
    (setq lyr (vla-Add lays "BP-NOPLOT")))
  (vl-catch-all-apply '(lambda () (vla-put-Plottable lyr :vlax-false)))
  "BP-NOPLOT")

;;; ---------------------------------------------------------------------------
;;; dialog
;;; ---------------------------------------------------------------------------
(defun bp:dcl-path ( / p fp)
  (if (setq p (findfile "BatchPlot.dcl"))
    p
    (progn
      (setq p (vl-filename-mktemp "BatchPlot" nil ".dcl"))
      (setq fp (open p "w"))
      (foreach line
       (list
        "batchplot : dialog {"
        "  label = \"Batch Plot - Windows\";"
        "  : boxed_column {"
        "    label = \"Page setup applied to every sheet\";"
        "    : row { : text { label = \"Printer / Plotter:\"; width = 18; }"
        "            : popup_list { key = \"device\"; width = 46; } }"
        "    : row { : text { label = \"Paper size:\"; width = 18; }"
        "            : popup_list { key = \"paper\"; width = 46; } }"
        "    : row { : text { label = \"Plot style table:\"; width = 18; }"
        "            : popup_list { key = \"style\"; width = 46; } }"
        "    : row { : text { label = \"Orientation:\"; width = 18; }"
        "            : radio_button { key = \"portrait\";  label = \"Portrait\"; }"
        "            : radio_button { key = \"landscape\"; label = \"Landscape\"; } }"
        "    : row { : toggle { key = \"styles\"; label = \"Plot with plot styles\"; }"
        "            : toggle { key = \"lwt\";    label = \"Plot lineweights\"; } }"
        "  }"
        "  : text { label = \"Then pick windows. PUBLISH opens - choose PDF or printer there.\"; }"
        "  : row {"
        "    : button { key = \"accept\"; label = \"Pick Windows  >>\"; is_default = true; width = 20; }"
        "    : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; width = 12; }"
        "  }"
        "}")
        (write-line line fp))
      (close fp)
      p)))

(defun bp:dialog ( / dcl-id devs styls papers result)
  (setq dcl-id (load_dialog (bp:dcl-path)))
  (if (< dcl-id 0) (progn (princ "\nCould not load dialog.") (exit)))
  (if (not (new_dialog "batchplot" dcl-id))
    (progn (unload_dialog dcl-id) (princ "\nCould not open dialog.") (exit)))
  (setq devs (bp:device-list) styls (bp:style-list))
  (if (null *bp-device*) (setq *bp-device* (car devs)))
  (setq papers (bp:paper-list *bp-device*))
  (if (null *bp-paper*) (setq *bp-paper* (car papers)))
  (bp:fill-list "device" devs *bp-device*)
  (bp:fill-list "paper"  papers *bp-paper*)
  (bp:fill-list "style"  styls *bp-style*)
  (set_tile "portrait"  (if (= *bp-orient* "portrait")  "1" "0"))
  (set_tile "landscape" (if (= *bp-orient* "landscape") "1" "0"))
  (set_tile "styles" *bp-styles*) (set_tile "lwt" *bp-lwt*)
  (action_tile "device"
    "(setq *bp-device* (bp:nth (atoi $value) devs))
     (setq papers (bp:paper-list *bp-device*))
     (bp:fill-list \"paper\" papers *bp-paper*)")
  (action_tile "paper" "(setq *bp-paper* (bp:nth (atoi $value) papers))")
  (action_tile "style" "(setq *bp-style* (bp:nth (atoi $value) styls))")
  (action_tile "accept"
    "(progn
       (setq *bp-orient* (if (= (get_tile \"portrait\") \"1\") \"portrait\" \"landscape\"))
       (setq *bp-styles* (get_tile \"styles\") *bp-lwt* (get_tile \"lwt\"))
       (done_dialog 1))")
  (action_tile "cancel" "(done_dialog 0)")
  (setq result (start_dialog))
  (unload_dialog dcl-id)
  (= result 1))

;;; ---------------------------------------------------------------------------
;;; page setup: device/paper/style/orientation, plot the LAYOUT at 1:1.
;;; (Centring comes from the viewport being physically centred, not from here.)
;;; ---------------------------------------------------------------------------
(defun bp:set-pagesetup (lay)
  (vl-catch-all-apply
    '(lambda ()
      (vla-put-ConfigName lay *bp-device*)
      (vla-RefreshPlotDeviceInfo lay)
      (if *bp-paper* (vla-put-CanonicalMediaName lay *bp-paper*))
      (vla-put-PlotType lay acLayout)
      (vla-put-UseStandardScale lay :vlax-true)
      (vla-put-StandardScale lay acScaleToFit)
      (vla-put-PlotRotation lay (if (= *bp-orient* "landscape") ac90degrees ac0degrees))
      (if (and *bp-style* (/= *bp-style* "(none)")) (vla-put-StyleSheet lay *bp-style*))
      (vla-put-PlotWithPlotStyles  lay (if (= *bp-styles* "1") :vlax-true :vlax-false))
      (vla-put-PlotWithLineweights lay (if (= *bp-lwt* "1") :vlax-true :vlax-false))))
  (princ))

;;; ---------------------------------------------------------------------------
;;; build ONE sheet: viewport from MVIEW Fit (real paper), reshaped to window
;;; aspect, physically centred, zoomed to show exactly the window.
;;; ---------------------------------------------------------------------------
(defun bp:make-sheet (lname pt1 pt2 / lays lay vp ww wh cx cy fpw fph s vpw vph ctr)
  (setq lays (vla-get-Layouts (bp:get-doc))
        ww (abs (- (car pt2)  (car pt1)))
        wh (abs (- (cadr pt2) (cadr pt1)))
        cx (/ (+ (car pt1)  (car pt2))  2.0)
        cy (/ (+ (cadr pt1) (cadr pt2)) 2.0))
  (if (< ww 1e-8) (setq ww 1.0))
  (if (< wh 1e-8) (setq wh 1.0))

  (command "._-layout" "_new" lname)
  (setvar "CTAB" lname)
  (setq lay (vla-Item lays lname))
  (bp:set-pagesetup lay)                         ; paper FIRST so Fit is right

  (vl-catch-all-apply
    '(lambda ()
       (command "._pspace")
       (command "._erase" "_all" "")
       (command "._mview" "_fit")))
  (command)

  (setq vp (vl-catch-all-apply '(lambda () (vlax-ename->vla-object (entlast)))))
  (if (or (null vp) (vl-catch-all-error-p vp))
    nil
    (progn
      (vl-catch-all-apply
        '(lambda ()
           ;; printable area (paper units) = the MVIEW-Fit viewport
           (setq fpw (vla-get-Width vp) fph (vla-get-Height vp) ctr (vla-get-Center vp))
           ;; reshape to window aspect, keep it centred in the printable area
           (setq s (min (/ fpw ww) (/ fph wh)) vpw (* ww s) vph (* wh s))
           (vla-put-Width  vp vpw)
           (vla-put-Height vp vph)
           (vla-put-Center vp ctr)))
      ;; show exactly the window inside the (now window-aspect) viewport
      (vl-catch-all-apply
        '(lambda ()
           (command "._mspace")
           (command "._zoom" "_center" (list cx cy) wh)
           (command "._pspace")))
      (command)
      (vl-catch-all-apply '(lambda () (vla-put-Layer vp (bp:ensure-noplot))))
      t)))

;;; ---------------------------------------------------------------------------
;;; delete temporary sheets
;;; ---------------------------------------------------------------------------
(defun bp:purge-temp ( / lays names)
  (setq lays (vla-get-Layouts (bp:get-doc)) names '())
  (vlax-for l lays
    (if (= 0 (vl-string-search *bp-prefix* (strcase (vla-get-Name l))))
      (setq names (cons (vla-get-Name l) names))))
  (if (= 0 (vl-string-search *bp-prefix* (strcase (getvar "CTAB"))))
    (setvar "CTAB" "Model"))
  (foreach nm names (vl-catch-all-apply '(lambda () (vla-Delete (vla-Item lays nm)))))
  (length names))

(defun C:BATCHPLOTCLEAN ( / k)
  (setq k (bp:purge-temp))
  (princ (strcat "\nRemoved " (itoa k) " temporary sheet(s)."))
  (princ))

;;; ===========================================================================
;;; MAIN
;;; ===========================================================================
(defun C:BATCHPLOT ( / windows pt1 pt2 i n startTab fdia bgp pcol osm made)
  (if (not (bp:dialog)) (progn (princ "\nCancelled.") (exit)))
  (setq startTab (getvar "CTAB"))
  (bp:purge-temp)

  (setq windows '() osm (getvar "OSMODE")) (setvar "OSMODE" 0)
  (princ "\n--- Pick window corners (ENTER at first corner to finish) ---")
  (while (setq pt1 (getpoint "\nWindow first corner (ENTER to finish): "))
    (if (setq pt2 (getcorner pt1 "\nOpposite corner: "))
      (progn (setq windows (append windows (list (list pt1 pt2))))
             (princ (strcat "\n  Stored window " (itoa (length windows)))))))
  (setvar "OSMODE" osm)
  (if (null windows)
    (progn (setvar "CTAB" startTab) (princ "\nNo windows picked.") (exit)))
  (setq n (length windows))

  (setvar "CMDECHO" 0)
  (princ (strcat "\n\nBuilding " (itoa n) " sheet(s) ...\n"))
  (setq i 1 made 0)
  (foreach win windows
    (princ (strcat "\n  Sheet " (itoa i) " of " (itoa n) " ..."))
    (if (bp:make-sheet (strcat *bp-prefix* (itoa i)) (car win) (cadr win))
      (setq made (1+ made)))
    (setq i (1+ i)))
  (setvar "CMDECHO" 1)
  (if (= made 0)
    (progn (setvar "CTAB" startTab) (princ "\nCould not build any sheets.") (exit)))

  (setq fdia (getvar "FILEDIA") bgp (getvar "BACKGROUNDPLOT") pcol (getvar "PUBLISHCOLLATE"))
  (setvar "FILEDIA" 1) (setvar "BACKGROUNDPLOT" 0) (setvar "PUBLISHCOLLATE" 1)
  (princ (strcat "\n\n" (itoa made) " sheet(s) ready. PUBLISH dialog opens."
                 "\n  PDF   : Publish to = PDF."
                 "\n  Print : Publish to = Plotter named in page setup.\n"))
  (command "._publish")
  (setvar "FILEDIA" fdia) (setvar "BACKGROUNDPLOT" bgp) (setvar "PUBLISHCOLLATE" pcol)

  (initget "Yes No")
  (if (/= "No" (getkword "\nDelete the temporary BP-WIN-* sheets now? [Yes/No] <Yes>: "))
    (progn (bp:purge-temp) (princ "\nTemporary sheets removed.")))
  (princ))

(princ "\nBatchPlot loaded.  Commands:  BATCHPLOT   (and BATCHPLOTCLEAN)")
(princ)
