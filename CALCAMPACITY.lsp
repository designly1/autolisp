;;; ------------------------------------------------------------------------
;;; CALCAMPACITY.lsp
;;;
;;; Command: CALCAMPACITY
;;;   On each selected block, reads AWG, CONDUCTOR_MATERIAL, TEMP_RATING,
;;;   and SETS and writes AMPACITY. Ampacity is NEC Table 310.16 (same
;;;   table as dj-comelec src/lib/conductor.ts): the 60, 75, or 90 C
;;;   column named by TEMP_RATING ("75°C", "75C", "75"), times SETS.
;;;   Missing SETS counts as 1. No ambient or bundling derating.
;;;
;;;   Uses the current selection. With nothing selected, every conductor
;;;   block in the drawing is updated: model space (even while a layout
;;;   is active), every sheet, nested inserts, and loaded xrefs.
;;;   A selection that contains no blocks is left alone. Blocks with no
;;;   AWG value are not conductors. AWG may be a dynamic property or an
;;;   attribute.
;;;   Example: #3/0 AL, 75 C, 1 set -> 155. 90 C -> 175.
;;; ------------------------------------------------------------------------

(vl-load-com)

;; (size cu60 cu75 cu90 al60 al75 al90). 0 means that column has no rating.
(setq *amp-table*
  '(
    ("14"   15  20  25   0   0   0)
    ("12"   20  25  30  15  20  25)
    ("10"   30  35  40  25  30  35)
    ("8"    40  50  55  35  40  45)
    ("6"    55  65  75  40  50  55)
    ("4"    70  85  95  55  65  75)
    ("3"    85 100 115  65  75  85)
    ("2"    95 115 130  75  90 100)
    ("1"   110 130 150  85 100 115)
    ("1/0" 125 150 170 100 120 135)
    ("2/0" 145 175 195 115 135 150)
    ("3/0" 165 200 225 130 155 175)
    ("4/0" 195 230 260 150 180 205)
    ("250"  215 255 290 170 205 230)
    ("300"  240 285 320 195 230 260)
    ("350"  260 310 350 210 250 280)
    ("400"  280 335 380 225 270 305)
    ("500"  320 380 430 260 310 350)
    ("600"  350 420 475 285 340 385)
    ("700"  385 460 520 315 375 425)
    ("750"  400 475 535 320 385 435)
    ("800"  410 490 555 330 395 445)
    ("900"  435 520 585 355 425 480)
    ("1000" 455 545 615 375 445 500)
    ("1250" 495 590 665 405 485 545)
    ("1500" 525 625 705 435 520 585)
    ("1750" 545 650 735 455 545 615)
    ("2000" 555 665 750 470 560 630)
  )
)

(defun amp:props (obj / r)
  (setq r (vl-catch-all-apply 'vlax-invoke (list obj 'GetDynamicBlockProperties)))
  (if (vl-catch-all-error-p r) nil r)
)

(defun amp:find (props name / p hit)
  (setq hit nil)
  (foreach p props
    (if (and (null hit)
             (= (strcase name) (strcase (vla-get-propertyname p)))
        )
      (setq hit p)
    )
  )
  hit
)

(defun amp:value (prop / r)
  (setq r (vl-catch-all-apply 'vla-get-value (list prop)))
  (if (vl-catch-all-error-p r) nil (vlax-variant-value r))
)

(defun amp:as-str (v)
  (cond
    ((= (type v) 'STR) (vl-string-trim " \t" v))
    ((= (type v) 'INT) (itoa v))
    ((numberp v) (rtos v 2 8))
    (t "")
  )
)

;; "#3/0", "3/0 AWG", "250 kcmil", "500 MCM" -> "3/0" / "250" / "500".
(defun amp:norm-size (s / u suf)
  (setq u (strcase (vl-string-trim " \t" s)))
  (while (and (> (strlen u) 0) (= (substr u 1 1) "#"))
    (setq u (substr u 2))
  )
  (setq u (vl-string-translate " " "" u))
  (foreach suf '("KCMIL" "MCM" "AWG" "KCM")
    (if (and (> (strlen u) (strlen suf))
             (= (substr u (1+ (- (strlen u) (strlen suf)))) suf)
        )
      (setq u (substr u 1 (- (strlen u) (strlen suf))))
    )
  )
  u
)

(defun amp:norm-mat (v / u)
  (setq u (strcase (amp:as-str v)))
  (cond
    ((member u '("AL" "ALUM" "ALUMINUM")) "AL")
    ((member u '("CU" "CU." "COPPER")) "CU")
    (t nil)
  )
)

;; First integer in the value: 75, "75", "75C", "75°C", "75%%dC".
(defun amp:leading-int (v / s i c n)
  (cond
    ((numberp v) (fix (+ v 0.5)))
    ((= (type v) 'STR)
     (setq s (strcase (vl-string-trim " \t" v))
           s (vl-string-subst "" "%%D" s)
           i 1
           n ""
     )
     (while (and (<= i (strlen s))
                 (setq c (substr s i 1))
                 (<= 48 (ascii c) 57)
            )
       (setq n (strcat n c)
             i (1+ i)
       )
     )
     (if (> (strlen n) 0) (atoi n) nil)
    )
    (t nil)
  )
)

;; 60, 75, or 90 from a TEMP_RATING value. nil when it is not one of those.
(defun amp:parse-temp (v / n)
  (setq n (amp:leading-int v))
  (if (member n '(60 75 90)) n nil)
)

;; Whole number >= 1, or nil. A missing property is the caller's default.
(defun amp:whole (v / n)
  (setq n (amp:leading-int v))
  (if (and n (>= n 1)) n nil)
)

(defun amp:per-conductor (size mat temp / row col)
  (setq row (assoc size *amp-table*)
        col (cond ((= temp 60) 0) ((= temp 75) 1) ((= temp 90) 2))
  )
  (if (and row col)
    (progn
      (setq col (nth (+ col (if (= mat "CU") 1 4)) row))
      (if (and col (> col 0)) col nil)
    )
  )
)

(defun amp:readonly-p (prop)
  (and (vlax-property-available-p prop 'ReadOnly)
       (= :vlax-true (vla-get-readonly prop))
  )
)

;; Writes amps in the parameter's own type. Returns an error string, or nil.
(defun amp:put (prop amps / raw cur vt text attempts r err)
  (setq raw (vla-get-value prop)
        vt (vlax-variant-type raw)
        cur (vlax-variant-value raw)
        text (if (and (= (type cur) 'STR)
                      (wcmatch (strcase (vl-string-trim " \t" cur)) "*A")
                 )
               (strcat (itoa amps) "A")
               (itoa amps)
             )
        attempts (cond
                   ((= vt 8) (list text))
                   ((member vt '(2 3)) (list amps (float amps)))
                   (t (list (float amps) amps text))
                 )
        err nil
  )
  (while attempts
    (setq r (vl-catch-all-apply 'vla-put-value (list prop (car attempts)))
          attempts (cdr attempts)
    )
    (cond
      ((not (vl-catch-all-error-p r))
       (setq attempts nil err nil)
      )
      ((null attempts)
       (setq err (vl-catch-all-error-message r))
      )
    )
  )
  err
)

(defun amp:blkname (obj)
  (if (and (vlax-property-available-p obj 'IsDynamicBlock)
           (= :vlax-true (vla-get-isdynamicblock obj))
      )
    (vla-get-effectivename obj)
    (vla-get-name obj)
  )
)

;; Attribute text, or nil when the insert has no such tag.
(defun amp:attr (ename tag / want e d hit)
  (setq want (strcase tag)
        e (entnext ename)
        hit nil
  )
  (while (and (null hit) e (setq d (entget e)) (= "ATTRIB" (cdr (assoc 0 d))))
    (if (= want (strcase (cdr (assoc 2 d))))
      (setq hit (if (cdr (assoc 1 d)) (cdr (assoc 1 d)) ""))
    )
    (setq e (entnext e))
  )
  hit
)

;; Dynamic property value, otherwise the attribute of the same name.
(defun amp:get-val (ename props name / p)
  (setq p (and props (amp:find props name)))
  (if p (amp:value p) (amp:attr ename name))
)

(defun amp:tag-p (ename tag / want e d hit)
  (setq want (strcase tag)
        e (entnext ename)
        hit nil
  )
  (while (and (null hit) e (setq d (entget e)) (= "ATTRIB" (cdr (assoc 0 d))))
    (if (= want (strcase (cdr (assoc 2 d))))
      (setq hit T)
    )
    (setq e (entnext e))
  )
  hit
)

;; Non-blank AWG on a dynamic property or an attribute.
(defun amp:conductor-p (ename / obj s)
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ename)))
  (if (vl-catch-all-error-p obj)
    nil
    (progn
      (setq s (vl-string-trim " \t" (amp:as-str (amp:get-val ename (amp:props obj) "AWG"))))
      (> (strlen s) 0)
    )
  )
)

;; Writes an attribute. Returns an error string, or nil.
(defun amp:put-attr (ename tag text / want e d obj r)
  (setq want (strcase tag)
        e (entnext ename)
        r (strcat "no " tag " attribute")
  )
  (while (and e (setq d (entget e)) (= "ATTRIB" (cdr (assoc 0 d))))
    (if (= want (strcase (cdr (assoc 2 d))))
      (progn
        (setq obj (vlax-ename->vla-object e)
              r (vl-catch-all-apply 'vla-put-textstring (list obj text))
              r (if (vl-catch-all-error-p r) (vl-catch-all-error-message r) nil)
              e nil
        )
      )
      (setq e (entnext e))
    )
  )
  r
)

;; Inserts in one block definition, then inserts nested inside those blocks.
;; seen stops a block from being walked twice. Returns (seen found).
(defun amp:walk (bname seen found / e d sub)
  (cond
    ((or (null bname) (= bname "") (member (strcase bname) seen))
     (list seen found)
    )
    (t
     (setq seen (cons (strcase bname) seen)
           e (tblobjname "BLOCK" bname)
     )
     (if e
       (while (setq e (entnext e))
         (setq d (entget e))
         (if (= "INSERT" (cdr (assoc 0 d)))
           (progn
             (setq found (cons e found)
                   sub (amp:walk (cdr (assoc 2 d)) seen found)
                   seen (car sub)
                   found (cadr sub)
             )
           )
         )
       )
     )
     (list seen found)
    )
  )
)

;; Every placed insert: model space, each sheet, nested blocks, and xrefs.
;; ssget on a layout only sees that sheet, so it cannot be used here.
(defun amp:drawing-inserts (/ doc pair seen found)
  (setq seen nil
        found nil
        doc (vla-get-activedocument (vlax-get-acad-object))
        pair (amp:walk "*Model_Space" seen found)
        seen (car pair)
        found (cadr pair)
  )
  (vlax-for lay (vla-get-layouts doc)
    (setq pair (amp:walk (vla-get-name (vla-get-block lay)) seen found)
          seen (car pair)
          found (cadr pair)
    )
  )
  found
)

(defun amp:ss-list (ss / i out)
  (setq out nil i 0)
  (if ss
    (repeat (sslength ss)
      (setq out (cons (ssname ss i) out)
            i (1+ i)
      )
    )
  )
  out
)

(defun amp:union (a b / e)
  (foreach e b
    (if (not (member e a))
      (setq a (cons e a))
    )
  )
  a
)

(defun amp:keep-conductors (lst / e out r)
  (setq out nil)
  (foreach e lst
    (setq r (vl-catch-all-apply 'amp:conductor-p (list e)))
    (if (and (not (vl-catch-all-error-p r)) r)
      (setq out (cons e out))
    )
  )
  out
)

(defun amp:join (lst sep / s p)
  (setq s "")
  (foreach p lst
    (if (and p (> (strlen p) 0))
      (setq s (if (= s "") p (strcat s sep p)))
    )
  )
  s
)

(defun amp:take (lst n / out)
  (setq out nil)
  (while (and lst (> n 0))
    (setq out (cons (car lst) out)
          lst (cdr lst)
          n (1- n)
    )
  )
  (reverse out)
)

(defun amp:block-names (enames / en obj n names)
  (setq names nil)
  (foreach en enames
    (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
    (if (not (vl-catch-all-error-p obj))
      (progn
        (setq n (vl-catch-all-apply 'amp:blkname (list obj)))
        (if (and (not (vl-catch-all-error-p n))
                 (> (strlen n) 0)
                 (not (member (strcase n) (mapcar 'strcase names)))
            )
          (setq names (cons n names))
        )
      )
    )
  )
  (reverse names)
)

;; Sets AMPACITY. Returns T, or prints why and returns nil.
(defun amp:apply (ename / obj props name awg mat sets temp per total err ampProp raw text)
  (setq obj (vlax-ename->vla-object ename)
        name (amp:blkname obj)
        props (amp:props obj)
        raw (amp:get-val ename props "AWG")
        awg (amp:norm-size (amp:as-str raw))
  )
  (cond
    ((and (null props) (null raw))
     (princ (strcat "\nCALCAMPACITY: " name " is not a dynamic block."))
     nil
    )
    ((= awg "")
     (princ (strcat "\nCALCAMPACITY: " name " has no AWG parameter."))
     nil
    )
    ((and (null (and props (amp:find props "CONDUCTOR_MATERIAL")))
          (not (amp:tag-p ename "CONDUCTOR_MATERIAL"))
     )
     (princ (strcat "\nCALCAMPACITY: " name " has no CONDUCTOR_MATERIAL parameter."))
     nil
    )
    ((null (setq mat (amp:norm-mat (amp:get-val ename props "CONDUCTOR_MATERIAL"))))
     (princ (strcat "\nCALCAMPACITY: " name " CONDUCTOR_MATERIAL must be AL or CU."))
     nil
    )
    ((and (or (and props (amp:find props "SETS"))
              (amp:tag-p ename "SETS")
          )
          (null (setq sets (amp:whole (amp:get-val ename props "SETS"))))
     )
     (princ (strcat "\nCALCAMPACITY: " name " SETS must be a whole number >= 1."))
     nil
    )
    ((and (null (setq temp (and props (amp:find props "TEMP_RATING"))))
          (not (amp:tag-p ename "TEMP_RATING"))
     )
     (princ (strcat "\nCALCAMPACITY: " name " has no TEMP_RATING parameter."))
     nil
    )
    ((null (setq temp (amp:parse-temp (amp:get-val ename props "TEMP_RATING"))))
     (princ (strcat "\nCALCAMPACITY: " name " TEMP_RATING must be 60C, 75C, or 90C."))
     nil
    )
    ((and (null (setq ampProp (and props (amp:find props "AMPACITY"))))
          (not (amp:tag-p ename "AMPACITY"))
     )
     (princ (strcat "\nCALCAMPACITY: " name " has no AMPACITY parameter."))
     nil
    )
    ((and ampProp (amp:readonly-p ampProp))
     (princ (strcat "\nCALCAMPACITY: " name " AMPACITY is read-only."))
     nil
    )
    (t
     (if (null sets) (setq sets 1))
     (setq per (amp:per-conductor awg mat temp))
     (cond
       ((not (assoc awg *amp-table*))
        (princ (strcat "\nCALCAMPACITY: " name " size \"" awg "\" is not in NEC 310.16."))
        nil
       )
       ((null per)
        (princ (strcat "\nCALCAMPACITY: " name " " awg " " mat " has no " (itoa temp) "C ampacity."))
        nil
       )
       ((progn
          (setq total (* per sets)
                text (itoa total)
                err (if ampProp
                      (amp:put ampProp total)
                      (progn
                        (setq raw (amp:attr ename "AMPACITY"))
                        (if (and raw (wcmatch (strcase (vl-string-trim " \t" raw)) "*A"))
                          (setq text (strcat text "A"))
                        )
                        (amp:put-attr ename "AMPACITY" text)
                      )
                    )
          )
          err
        )
        (princ (strcat "\nCALCAMPACITY: " name " could not set AMPACITY: " err))
        nil
       )
       (t
        (vl-catch-all-apply 'vla-update (list obj))
        (princ (strcat "\nCALCAMPACITY: " name " "
                       awg " " mat " x " (itoa sets)
                       " @ " (itoa temp) "C = " (itoa total)
               )
        )
        t
       )
     )
    )
  )
)

(defun c:CALCAMPACITY (/ *error* doc picked found todo en ok skip r tab switched names)
  (defun *error* (msg)
    (if switched
      (progn
        (setvar "TILEMODE" 0)
        (if tab (setvar "CTAB" tab))
      )
    )
    (if doc (vla-endundomark doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nCALCAMPACITY error: " msg))
    )
    (princ)
  )

  ;; A layout's ssget misses model space. Walk the drawing instead.
  ;; A selection that contains no blocks stays empty instead of falling through.
  (setq switched nil
        doc nil
        picked (and (setq picked (ssget "_I")) (> (sslength picked) 0))
        found (if picked
                (amp:ss-list (ssget "_I" '((0 . "INSERT"))))
                (amp:drawing-inserts)
              )
        todo (if picked found (amp:keep-conductors found))
  )

  ;; Still nothing: hop to model space and select there, then return.
  (if (and (not picked) (null todo) (= (getvar "TILEMODE") 0))
    (progn
      (setq tab (getvar "CTAB")
            switched T
      )
      (setvar "TILEMODE" 1)
      (setq found (amp:union found (amp:ss-list (ssget "_X" '((0 . "INSERT")))))
            todo (amp:keep-conductors found)
      )
      (setvar "TILEMODE" 0)
      (setvar "CTAB" tab)
      (setq switched nil)
    )
  )

  (cond
    ((null found)
     (princ (if picked "\nNo blocks in the selection." "\nNo blocks in the drawing."))
    )
    ((and (not picked) (null todo))
     (princ (strcat "\nNo conductor blocks found. Checked "
                    (itoa (length found)) " block reference(s)."
            )
     )
     (setq names (amp:take (amp:block-names found) 20))
     (if names
       (princ (strcat "\nBlocks: " (amp:join names ", ")))
     )
    )
    (t
     (setq doc (vla-get-activedocument (vlax-get-acad-object))
           ok 0
           skip 0
     )
     (vla-startundomark doc)
     (foreach en todo
       (setq r (vl-catch-all-apply 'amp:apply (list en)))
       (cond
         ((vl-catch-all-error-p r)
          (princ (strcat "\nCALCAMPACITY: " (vl-catch-all-error-message r)))
          (setq skip (1+ skip))
         )
         (r (setq ok (1+ ok)))
         (t (setq skip (1+ skip)))
       )
     )
     (vla-endundomark doc)
     (setq doc nil)
     (sssetfirst nil nil)
     (princ (strcat "\nSet AMPACITY on " (itoa ok) " block(s)."))
     (if (> skip 0)
       (princ (strcat " " (itoa skip) " skipped."))
     )
    )
  )
  (princ)
)

(princ "\nCALCAMPACITY loaded. Type CALCAMPACITY. With nothing selected, every conductor is updated.")
(princ)
