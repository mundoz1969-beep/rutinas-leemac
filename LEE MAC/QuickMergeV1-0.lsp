;;---------------------=={ Quick Merge & Split }==----------------------;;
;;                                                                      ;;
;;  This program defines two commands to facilitate quick merging and   ;;
;;  unmerging (splitting) of table cells.                               ;;
;;                                                                      ;;
;;  Quick Merge (QMRG)                                                  ;;
;;  -----------------------------------                                 ;;
;;  On issuing the command syntax 'QMRG', the user may window-select a  ;;
;;  region of table cells to be merged (in visible tables on unlocked   ;;
;;  layers), and the program will automatically merge all cells in the  ;;
;;  selection (which may include cells that are already merged).        ;;
;;                                                                      ;;
;;  Quick Split (QSPL)                                                  ;;
;;  -----------------------------------                                 ;;
;;  On issuing the command syntax 'QSPL', the user may pick a merged    ;;
;;  cell (in a visible table on an unlocked layer), and the cell will   ;;
;;  be immediately split into the number of rows & columns that it      ;;
;;  spans.                                                              ;;
;;----------------------------------------------------------------------;;
;;  Author:  Lee Mac, Copyright © 2025  -  www.lee-mac.com              ;;
;;----------------------------------------------------------------------;;
;;  Version 1.0    -    2025-09-15                                      ;;
;;                                                                      ;;
;;  - First release.                                                    ;;
;;----------------------------------------------------------------------;;

;;----------------------------------------------------------------------;;
;; Quick Merge                                                          ;;
;;----------------------------------------------------------------------;;

(defun c:qmrg ( / *error* col lst mrg obj row sel )

    (defun *error* ( msg )
        (LM:endundo (LM:acdoc))
        (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
            (princ (strcat "\nError: " msg))
        )
        (princ)
    )

    (cond
        (   (null (setq lst (LM:getvisibleunlockedtables)))
            (princ "\nNo visible & unlocked tables found in the current layout.")
        )
        (   (setq sel (LM:getcellselection "\nSpecify first corner of cell selection: " lst))
            (LM:startundo (LM:acdoc))
            (apply 'vla-mergecells (cons (car sel) (LM:getmergedextent (car sel) (cdr sel))))
            (LM:endundo (LM:acdoc))
        )
    )
    (princ)
)

;;----------------------------------------------------------------------;;
;; Quick Split                                                          ;;
;;----------------------------------------------------------------------;;

(defun c:qspl ( / *error* lst mnc mnr mxc mxr pt1 sel )

    (defun *error* ( msg )
        (LM:endundo (LM:acdoc))
        (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
            (princ (strcat "\nError: " msg))
        )
        (princ)
    )

    (cond
        (   (null (setq lst (LM:getvisibleunlockedtables)))
            (princ "\nNo visible & unlocked tables found in the current layout.")
        )
        (   (progn
                (while
                    (cond
                        (   (null (setq pt1 (getpoint "\nPick merged cell: ")))
                            nil
                        )
                        (   (not (setq sel (LM:getcell lst (trans pt1 1 0))))
                            (princ "\nPoint is not inside an unlocked table cell.")
                        )
                        (   (= :vlax-false (vla-ismergedcell (car sel) (cadr sel) (caddr sel) 'mnr 'mxr 'mnc 'mxc))
                            (princ "\nCell is not merged.")
                        )
                    )
                )
            )
        )
        (   t
            (LM:startundo (LM:acdoc))
            (vla-unmergecells (car sel) mnr mxr mnc mxc)
            (LM:endundo (LM:acdoc))
        )
    )
    (princ)
)

;; Get Merged Extent  -  Lee Mac
;; Expands the supplied row and column range to account for merged cells
;; obj - [vla] Table object
;; lst - [lst] List of (<min row> <max row> <min col> <max col>)
;; Returns new list of (<min row> <max row> <min col> <max col>)

(defun LM:getmergedextent ( obj lst / col mnc mnr mxc mxr old row )
    (setq old lst
          row (car old)
    )
    (repeat (- (cadr old) row -1)
        (setq col (caddr old))
        (repeat (- (cadddr old) col -1)
            (if (= :vlax-true (vla-ismergedcell obj row col 'mnr 'mxr 'mnc 'mxc))
                (setq lst
                    (list
                        (min (car    lst) mnr)
                        (max (cadr   lst) mxr)
                        (min (caddr  lst) mnc)
                        (max (cadddr lst) mxc)
                    )
                )
            )
            (setq col (1+ col))
        )
        (setq row (1+ row))
    )
    (if (not (equal old lst))
        (LM:getmergedextent obj lst)
        lst
    )
)

;; Get Cell Selection  -  Lee Mac
;; Prompts for a selection of table cells and returns a list of
;; (<vla table obj> <min row> <max row> <min col> <max col>)
;; msg - [str] Selection prompt
;; lst - [lst] List of candidate vla table objects

(defun LM:getcellselection ( msg lst / lst pt1 pt2 rtn tb1 tb2 )
    (cond
        (   (null lst))
        (   (progn
                (while
                    (and
                        (setq pt1 (getpoint msg))
                        (not (setq tb1 (LM:getcell lst (trans pt1 1 0))))
                    )
                    (princ "\nPoint is not inside an unlocked table cell.")
                )
                (null pt1)
            )
        )
        (   (progn
                (while
                    (cond
                        (   (null (setq pt2 (getcorner pt1 "\nSpecify opposite corner: ")))
                            nil
                        )
                        (   (not (setq tb2 (LM:getcell lst (trans pt2 1 0))))
                            (princ "\nPoint is not inside an unlocked table cell.")
                        )
                        (   (not (eq (car tb1) (car tb2)))
                            (princ "\nPoint is within a different table.")
                        )
                    )
                )
                pt2
            )
            (setq rtn
                (list
                    (car tb1)
                    (min (cadr  tb1) (cadr  tb2))
                    (max (cadr  tb1) (cadr  tb2))
                    (min (caddr tb1) (caddr tb2))
                    (max (caddr tb1) (caddr tb2))
                )
            )
        )
    )
    rtn
)

;; Get Visible Unlocked Tables  -  Lee Mac
;; Returns a list of all visible & unlocked AcDbTable objects

(defun LM:getvisibleunlockedtables ( / idx lst obj sel )
    (if
        (setq sel
            (ssget "_X"
                (vl-list*
                   '(000 . "ACAD_TABLE")
                    (if (= 1 (getvar 'cvport))
                        (cons 410 (getvar 'ctab))
                       '(410 . "Model")
                    )
                    (   (lambda ( / def lst )
                            (while (setq def (tblnext "layer" (not def)))
                                (if
                                    (or
                                        (minusp (cdr (assoc 62 def)))
                                        (< 0 (logand 5 (cdr (assoc 70 def))))
                                    )
                                    (setq lst (cons (cons 8 (LM:escapewildcards (cdr (assoc 2 def)))) lst))
                                )
                            )
                            (if lst (append '((-4 . "<NOT") (-4 . "<OR")) lst '((-4 . "OR>") (-4 . "NOT>"))))
                        )
                    )
                )
            )
        )
        (repeat (setq idx (sslength sel))
            (setq idx (1- idx)
                  obj (vlax-ename->vla-object (ssname sel idx))
            )
            (if (= :vlax-true (vla-get-visible obj))
                (setq lst (cons obj lst))
            )
        )
    )
    lst
)

;; Escape Wildcards  -  Lee Mac
;; Escapes wildcard special characters in a supplied string

(defun LM:escapewildcards ( str )
    (vl-list->string
        (apply 'append
            (mapcar
               '(lambda ( c )
                    (if (member c '(35 64 46 42 63 126 91 93 45 44))
                        (list 96 c)
                        (list c)
                    )
                )
                (vl-string->list str)
            )
        )
    )
)

;; Get Cell  -  Lee Mac
;; If the supplied point lies within a cell boundary,
;; returns a list of: (<VLA Table Object> <Row> <Col>)

(defun LM:getcell ( lst pnt / dir )
    (setq dir (vlax-3D-point (trans (getvar 'viewdir) 1 0))
          pnt (vlax-3D-point pnt)
    )
    (vl-some
       '(lambda ( tab / row col )
            (if (= :vlax-true (vla-hittest tab pnt dir 'row 'col))
                (list tab row col)
            )
        )
        lst
    )
)

;; Start Undo  -  Lee Mac
;; Opens an Undo Group.

(defun LM:startundo ( doc )
    (LM:endundo doc)
    (vla-startundomark doc)
)

;; End Undo  -  Lee Mac
;; Closes an Undo Group.

(defun LM:endundo ( doc )
    (while (= 8 (logand 8 (getvar 'undoctl)))
        (vla-endundomark doc)
    )
)

;; Active Document  -  Lee Mac
;; Returns the VLA Active Document Object

(defun LM:acdoc nil
    (eval (list 'defun 'LM:acdoc 'nil (vla-get-activedocument (vlax-get-acad-object))))
    (LM:acdoc)
)

;;----------------------------------------------------------------------;;

(vl-load-com)
(princ
    (strcat
        "\n:: QuickMerge.lsp | Version 1.0 | \\U+00A9 Lee Mac "
        ((lambda ( y ) (if (= y (menucmd "m=$(edtime,0,yyyy)")) y (strcat y "-" (menucmd "m=$(edtime,0,yyyy)")))) "2025")
        " www.lee-mac.com ::"
        "\n:: \"qmrg\" to merge | \"qspl\" to split ::"
    )
)
(princ)

;;----------------------------------------------------------------------;;
;;                             End of File                              ;;
;;----------------------------------------------------------------------;;