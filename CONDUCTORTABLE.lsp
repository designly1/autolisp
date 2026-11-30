;;; ------------------------------------------------------------------------
;;; CONDUCTORTABLE.lsp
;;;
;;; Command: CONDUCTORTABLE
;;;   Places a conductor schedule table. Same blocks and quantities as
;;;   LISTCONDUCTORS: the current selection, or the whole drawing when
;;;   nothing is selected. One data row per unique spec, plus a total.
;;;
;;;   Columns are TAG, QTY, CONDUCTOR. CONDUCTOR is the spec, for example
;;;   "1 set of 4 x #6 CU 75°C, 385A, + #10 CU EGC, PVC-SCH40, 3Φ".
;;;   QTY is the block count. The CONDUCTOR column is as wide as its text.
;;;
;;;   Uses the current table style. Pick the upper-left corner.
;;;   Loads LISTCONDUCTORS.lsp from this folder when it is not loaded.
;;; ------------------------------------------------------------------------

(vl-load-com)

(if *load-truename*
  (setq *ct-helpers* (strcat (vl-filename-directory *load-truename*) "/LISTCONDUCTORS.lsp"))
)

(defun ct:ready (/ f)
  (if (and (boundp 'lc:collect) (= 'SUBR (type lc:collect))
           (boundp 'lc:numstr) (= 'SUBR (type lc:numstr))
      )
    t
    (progn
      (setq f (cond
                ((and (boundp '*ct-helpers*) *ct-helpers* (findfile *ct-helpers*)) *ct-helpers*)
                ((findfile "LISTCONDUCTORS.lsp"))
              )
      )
      (if f
        (progn
          (load f)
          (and (boundp 'lc:collect) (= 'SUBR (type lc:collect)))
        )
      )
    )
  )
)

(defun ct:wcs (pt / w)
  (setq w (trans pt 1 0))
  (vlax-3d-point (list (car w) (cadr w) (if (caddr w) (caddr w) 0.0)))
)

(defun ct:cell (tbl r c text align)
  (vla-settext tbl r c (if text text ""))
  (vl-catch-all-apply 'vla-setcellalignment (list tbl r c align))
)

(defun ct:num (obj name fallback / m)
  (setq m (vl-catch-all-apply 'vlax-get-property (list obj name)))
  (if (and (not (vl-catch-all-error-p m)) (numberp m) (>= m 0.0))
    m
    fallback
  )
)

(defun ct:text-h (tbl r c fallback / h)
  (setq h (vl-catch-all-apply 'vla-gettextheight (list tbl r c)))
  (if (and (not (vl-catch-all-error-p h)) (numberp h) (> h 0.0))
    h
    fallback
  )
)

(defun ct:font (tbl r c / s)
  (setq s (vl-catch-all-apply 'vla-gettextstyle (list tbl r c)))
  (if (and (not (vl-catch-all-error-p s))
           (= (type s) 'STR)
           (/= s "")
           (tblsearch "STYLE" s)
      )
    s
    (getvar "TEXTSTYLE")
  )
)

;;; Table cells are mtext. textbox under-measures that font, so the column was too narrow.
(defun ct:ink (s h style / doc space ent mn mx ah err w)
  (cond
    ((or (/= (type s) 'STR) (= s "")) 0.0)
    (t
     (if (or (null h) (<= h 0.0)) (setq h 0.125))
     (setq doc (vla-get-activedocument (vlax-get-acad-object))
           space (if (= 1 (getvar "CVPORT"))
                   (vla-get-paperspace doc)
                   (vla-get-modelspace doc)
                 )
           ent (vl-catch-all-apply
                 'vla-addmtext
                 (list space (vlax-3d-point '(0.0 0.0 0.0)) 0.0 s)
               )
           w nil
     )
     (if (not (vl-catch-all-error-p ent))
       (progn
         (vl-catch-all-apply 'vla-put-visible (list ent :vlax-false))
         (if (and (= (type style) 'STR) (/= style "") (tblsearch "STYLE" style))
           (vl-catch-all-apply 'vla-put-stylename (list ent style))
         )
         (vl-catch-all-apply 'vla-put-height (list ent h))
         (setq ah (vl-catch-all-apply 'vla-get-height (list ent))
               err (vl-catch-all-apply 'vla-getboundingbox (list ent 'mn 'mx))
         )
         (if (not (vl-catch-all-error-p err))
           (setq mn (vl-catch-all-apply 'vlax-safearray->list (list mn))
                 mx (vl-catch-all-apply 'vlax-safearray->list (list mx))
           )
         )
         (if (and (not (vl-catch-all-error-p mn))
                  (not (vl-catch-all-error-p mx))
                  (listp mn) (listp mx)
                  (numberp (car mn)) (numberp (car mx))
             )
           (setq w (abs (- (car mx) (car mn))))
         )
         (if (and w (numberp ah) (> ah 1e-8))
           (setq w (* w (/ h ah)))
         )
         (vl-catch-all-apply 'vla-delete (list ent))
       )
     )
     (if (and w (>= w (* 0.35 (strlen s) h)))
       w
       (* (float (strlen s)) h)
     )
    )
  )
)

(defun ct:width (th margin style texts / m w s)
  (setq m 0.0)
  (foreach s texts
    (setq w (ct:ink s th style))
    (if (> w m) (setq m w))
  )
  (+ m (* 2.0 margin) th)
)

(defun ct:rows (tbl groups th / vm hh n i need)
  (setq vm (ct:num tbl "VertCellMargin" (* th 0.25))
        hh (ct:text-h tbl 2 0 th)
        n (+ (length groups) 3)
        i 0
  )
  (while (< i n)
    (setq need (+ (ct:text-h tbl i 0 hh) (* 2.0 vm) (* hh 0.35)))
    (vl-catch-all-apply 'vla-setrowheight (list tbl i need))
    (setq i (1+ i))
  )
)

;;; Size columns to one line of text. Header and data can use different heights.
(defun ct:size (tbl groups th tq / hm hh style specs tags nums wtag wqty wspec)
  (setq hm (ct:num tbl "HorzCellMargin" (* th 0.5))
        hh (ct:text-h tbl 2 2 th)
        style (ct:font tbl 2 2)
        specs nil
        tags '("TOTAL")
        nums (list (lc:numstr tq))
  )
  (foreach g groups
    (if (= (type (cadr g)) 'STR) (setq specs (cons (cadr g) specs)))
    (setq tags (cons (if (= (type (nth 7 g)) 'STR) (nth 7 g) "") tags)
          nums (cons (lc:numstr (nth 3 g)) nums)
    )
  )
  (setq wtag (max (ct:width hh hm style tags)
                  (ct:width (ct:text-h tbl 1 0 hh) hm (ct:font tbl 1 0) '("TAG" "TOTAL"))
            )
        wqty (max (ct:width hh hm style nums)
                  (ct:width (ct:text-h tbl 1 1 hh) hm (ct:font tbl 1 1) '("QTY"))
            )
        wspec (max (ct:width hh hm style specs)
                   (ct:width (ct:text-h tbl 1 2 hh) hm (ct:font tbl 1 2) '("CONDUCTOR"))
             )
  )
  (vla-setcolumnwidth tbl 0 wtag)
  (vla-setcolumnwidth tbl 1 wqty)
  (vla-setcolumnwidth tbl 2 wspec)
  (list wtag wqty wspec)
)

(defun ct:make (pt groups / doc space n th tbl r g tq widths)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        space (if (= 1 (getvar "CVPORT"))
                (vla-get-paperspace doc)
                (vla-get-modelspace doc)
              )
        n (length groups)
        th (getvar "TEXTSIZE")
        tq 0
  )
  (if (or (null th) (<= th 0.0)) (setq th 0.125))
  (setq tbl (vla-addtable space (ct:wcs pt) (+ n 3) 3 (* th 2.5) (* th 10.0)))
  (vl-catch-all-apply 'vla-put-regeneratetablesuppressed (list tbl :vlax-true))
  (vl-catch-all-apply 'vla-put-titlesuppressed (list tbl :vlax-false))
  (vl-catch-all-apply 'vla-put-headersuppressed (list tbl :vlax-false))
  (ct:cell tbl 0 0 "CONDUCTOR SCHEDULE" 5)
  (ct:cell tbl 1 0 "TAG" 5)
  (ct:cell tbl 1 1 "QTY" 5)
  (ct:cell tbl 1 2 "CONDUCTOR" 5)
  (setq r 2)
  (foreach g groups
    (ct:cell tbl r 0 (nth 7 g) 4)
    (ct:cell tbl r 1 (lc:numstr (nth 3 g)) 5)
    (ct:cell tbl r 2 (cadr g) 4)
    (setq tq (+ tq (nth 3 g))
          r (1+ r)
    )
  )
  (ct:cell tbl r 0 "TOTAL" 4)
  (ct:cell tbl r 1 (lc:numstr tq) 5)
  (ct:cell tbl r 2 "" 4)
  (vl-catch-all-apply 'vla-put-regeneratetablesuppressed (list tbl :vlax-false))
  (setq widths (ct:size tbl groups th tq))
  (vl-catch-all-apply 'vla-recomputetableblock (list tbl :vlax-true))
  (vla-setcolumnwidth tbl 0 (car widths))
  (vla-setcolumnwidth tbl 1 (cadr widths))
  (vla-setcolumnwidth tbl 2 (caddr widths))
  (ct:rows tbl groups th)
  tbl
)

(defun c:CONDUCTORTABLE (/ *error* doc res groups pt)
  (defun *error* (msg)
    (if doc (vla-endundomark doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nCONDUCTORTABLE error: " msg))
    )
    (princ)
  )

  (cond
    ((not (ct:ready))
     (princ "\nCONDUCTORTABLE: LISTCONDUCTORS.lsp was not found.")
    )
    (t
     (setq res (lc:collect)
           groups (cadr res)
     )
     (cond
       ((null groups)
        (lc:say-empty res)
       )
       ((setq pt (getpoint "\nSpecify insertion point: "))
        (setq doc (vla-get-activedocument (vlax-get-acad-object)))
        (vla-startundomark doc)
        (ct:make pt groups)
        (vla-endundomark doc)
        (setq doc nil)
        (princ (strcat "\nConductor schedule placed, "
                       (itoa (length groups))
                       (if (= (length groups) 1) " row." " rows.")
               )
        )
        (lc:say-empty res)
       )
     )
    )
  )
  (princ)
)

(if (not (and (boundp 'lc:collect) (= 'SUBR (type lc:collect))))
  (cond
    ((and (boundp '*ct-helpers*) *ct-helpers* (findfile *ct-helpers*))
     (load *ct-helpers*)
    )
    ((findfile "LISTCONDUCTORS.lsp")
     (load (findfile "LISTCONDUCTORS.lsp"))
    )
  )
)

(princ "\nCONDUCTORTABLE loaded. Select conductor blocks, or run it with nothing selected to schedule the whole drawing.")
(princ)
