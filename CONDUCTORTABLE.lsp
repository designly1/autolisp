;;; ------------------------------------------------------------------------
;;; CONDUCTORTABLE.lsp
;;;
;;; Command: CONDUCTORTABLE
;;;   Places a conductor schedule table. Same blocks as LISTCONDUCTORS:
;;;   the current selection, or the whole drawing when nothing is
;;;   selected. One data row per unique spec.
;;;
;;;   Columns are TAG, then one column per conductor value (see
;;;   *ct-cols*), shown as read from the block.
;;;   Each column is as wide as its text.
;;;
;;;   Uses the current table style. Pick the upper-left corner.
;;;   Text heights and margins are treated as paper sizes. In model space
;;;   they are scaled to the current annotation scale (CANNOSCALE). The table
;;;   does not rescale if the annotation scale is changed afterward.
;;;   Reloads LISTCONDUCTORS.lsp each time it runs.
;;; ------------------------------------------------------------------------

(vl-load-com)

;;; (value name . column header), left to right after TAG.
(setq *ct-cols*
  '(("SETS" . "SETS")
    ("CONDUCTORS" . "CONDUCTORS")
    ("AWG" . "AWG")
    ("CONDUCTOR_MATERIAL" . "MATERIAL")
    ("TEMP_RATING" . "TEMP RATING")
    ("AMPACITY" . "AMPACITY")
    ("GROUND_AWG" . "GROUND AWG")
    ("GROUND_MATERIAL" . "GROUND MATERIAL")
    ("CONDUIT_SIZE" . "CONDUIT SIZE")
    ("WIRING_METHOD" . "WIRING METHOD")
    ("PHASE" . "PHASE")
   )
)

;;; Loads LISTCONDUCTORS.lsp on every call, so an older copy left in the
;;; session is replaced. The full path comes first: findfile with a bare name
;;; only searches the AutoCAD support path.
(defun ct:ready (/ f)
  (setq f (cond
            ((findfile "C:\\Users\\jay.simons\\code\\autolisp\\LISTCONDUCTORS.lsp"))
            ((findfile "LISTCONDUCTORS.lsp"))
          )
  )
  (if f
    (not (vl-catch-all-error-p (vl-catch-all-apply 'load (list f))))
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
  (setq h (vl-catch-all-apply 'vla-getcelltextheight (list tbl r c)))
  (if (and (not (vl-catch-all-error-p h)) (numberp h) (> h 0.0))
    h
    fallback
  )
)

(defun ct:font (tbl r c / s)
  (setq s (vl-catch-all-apply 'vla-getcelltextstyle (list tbl r c)))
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
     ;; The measured box can still be too small, which wraps the text.
     (max (if w w 0.0) (* (float (strlen s)) h))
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
        n (+ (length groups) 2)
        i 0
  )
  (while (< i n)
    (setq need (+ (ct:text-h tbl i 0 hh) (* 2.0 vm) (* hh 0.35)))
    (vl-catch-all-apply 'vla-setrowheight (list tbl i need))
    (setq i (1+ i))
  )
)

;;; Size each column to one line of text. Header and data can use different heights.
(defun ct:size (tbl rows th / hm hh c widths head body)
  (setq hm (ct:num tbl "HorzCellMargin" (* th 0.5))
        hh (ct:text-h tbl 2 2 th)
        c 0
        widths nil
  )
  (repeat (length (car rows))
    (setq head (nth c (car rows))
          body (mapcar '(lambda (row) (nth c row)) (cdr rows))
          widths (cons (max (ct:width hh hm (ct:font tbl 2 c) body)
                            (ct:width (ct:text-h tbl 1 c hh) hm (ct:font tbl 1 c) (list head))
                       )
                       widths
                 )
          c (1+ c)
    )
  )
  (reverse widths)
)

(defun ct:widths (tbl widths / c w)
  (setq c 0)
  (foreach w widths
    (vla-setcolumnwidth tbl c w)
    (setq c (1+ c))
  )
)

;;; Drawing units per paper unit: 48 at 1/4" = 1'-0". Always 1 in paper space.
(defun ct:scale (/ v)
  (setq v (getvar "CANNOSCALEVALUE"))
  (if (and (/= 1 (getvar "CVPORT")) (numberp v) (> v 0.0))
    (/ 1.0 v)
    1.0
  )
)

;;; Multiply every cell's text height and the cell margins by sf.
(defun ct:apply-scale (tbl nrows ncols th sf / r c h m)
  (setq r 0)
  (while (< r nrows)
    (setq c 0)
    ;; The title row is one merged cell. Scaling it again would compound.
    (while (< c (if (= r 0) 1 ncols))
      (setq h (ct:text-h tbl r c th))
      (vl-catch-all-apply 'vla-setcelltextheight (list tbl r c (* h sf)))
      (setq c (1+ c))
    )
    (setq r (1+ r))
  )
  (foreach prop '("HorzCellMargin" "VertCellMargin")
    (setq m (ct:num tbl prop (* th 0.25)))
    (vl-catch-all-apply 'vlax-put-property (list tbl prop (* m sf)))
  )
)

;;; Cell text for one group, in column order.
(defun ct:record (g)
  (append
    (list (if (= (type (nth 7 g)) 'STR) (nth 7 g) ""))
    (mapcar '(lambda (col) (lc:get (nth 8 g) (car col))) *ct-cols*)
  )
)

(defun ct:make (pt groups / doc space th sf tbl rows row r c text widths)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        space (if (= 1 (getvar "CVPORT"))
                (vla-get-paperspace doc)
                (vla-get-modelspace doc)
              )
        th (getvar "TEXTSIZE")
        sf (ct:scale)
  )
  (if (or (null th) (<= th 0.0)) (setq th 0.125))
  ;; header, data
  (setq rows (cons (cons "TAG" (mapcar 'cdr *ct-cols*))
                   (mapcar 'ct:record groups)
             )
  )
  (setq tbl (vla-addtable space (ct:wcs pt) (1+ (length rows)) (length (car rows)) (* th sf 2.5) (* th sf 10.0)))
  (vl-catch-all-apply 'vla-put-regeneratetablesuppressed (list tbl :vlax-true))
  (vl-catch-all-apply 'vla-put-titlesuppressed (list tbl :vlax-false))
  (vl-catch-all-apply 'vla-put-headersuppressed (list tbl :vlax-false))
  (ct:cell tbl 0 0 "CONDUCTOR SCHEDULE" 5)
  (setq r 1)
  (foreach row rows
    (setq c 0)
    (foreach text row
      ;; TAG is left aligned below the header. Everything else is centered.
      (ct:cell tbl r c text (if (and (= c 0) (> r 1)) 4 5))
      (setq c (1+ c))
    )
    (setq r (1+ r))
  )
  (if (not (equal sf 1.0 1e-8))
    (ct:apply-scale tbl (1+ (length rows)) (length (car rows)) th sf)
  )
  (setq th (* th sf))
  (vl-catch-all-apply 'vla-put-regeneratetablesuppressed (list tbl :vlax-false))
  (setq widths (ct:size tbl rows th))
  (ct:widths tbl widths)
  (vl-catch-all-apply 'vla-recomputetableblock (list tbl :vlax-true))
  (ct:widths tbl widths)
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
     (princ "\nCONDUCTORTABLE: could not load LISTCONDUCTORS.lsp.")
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

(ct:ready)

(princ "\nCONDUCTORTABLE loaded. Select conductor blocks, or run it with nothing selected to schedule the whole drawing.")
(princ)
