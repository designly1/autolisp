;;; ------------------------------------------------------------------------
;;; LISTCONDUCTORS.lsp
;;;
;;; Command: LISTCONDUCTORS
;;;   Reads conductor dynamic-block properties on the selection and prints
;;;   one line per unique spec. Blocks that match on every value except
;;;   LENGTH are combined.
;;;
;;;   Values (the spec): CONDUCTORS, AWG, CONDUCTOR_MATERIAL, TEMP_RATING,
;;;   SETS, AMPACITY, GROUND_AWG, GROUND_MATERIAL, CONDUIT_SIZE,
;;;   WIRING_METHOD, PHASE.
;;;   CONDUIT_SIZE prints before WIRING_METHOD unless blank or N/A.
;;;   TAG is read from block attribute TAG, or dynamic property TAG when empty.
;;;
;;;   Prints TAG, QTY, LENGTH, and the spec, ordered by TAG.
;;;   QTY is the block count. LENGTH is the sum of LENGTH.
;;;   Missing LENGTH counts as 1.
;;;
;;;   Uses the current selection. With nothing selected, every block in
;;;   the drawing is listed. Blocks with no AWG value are skipped.
;;; ------------------------------------------------------------------------

(vl-load-com)

(defun lc:props (obj / r)
  (setq r (vl-catch-all-apply 'vlax-invoke (list obj 'GetDynamicBlockProperties)))
  (if (vl-catch-all-error-p r) nil r)
)

(defun lc:find (props name / p hit)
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

(defun lc:raw (prop / r)
  (if prop
    (progn
      (setq r (vl-catch-all-apply 'vla-get-value (list prop)))
      (if (vl-catch-all-error-p r) nil (vlax-variant-value r))
    )
  )
)

(defun lc:disp (v)
  (cond
    ((null v) "")
    ((= (type v) 'STR) (vl-string-trim " \t" v))
    ((= (type v) 'INT) (itoa v))
    ((numberp v)
     (if (equal v (fix v) 1e-8)
       (itoa (fix v))
       (vl-string-right-trim "0" (vl-string-right-trim "." (rtos v 2 6)))
     )
    )
    (t "")
  )
)

(defun lc:numstr (n)
  (cond
    ((null n) "0")
    ((and (numberp n) (equal n (fix n) 1e-6)) (itoa (fix n)))
    ((numberp n)
     (vl-string-right-trim "0" (vl-string-right-trim "." (rtos n 2 4)))
    )
    (t "0")
  )
)

;; Missing or blank -> missing (nil). Unreadable text -> 0.
(defun lc:real (v / s n)
  (cond
    ((null v) nil)
    ((numberp v) (float v))
    ((= (type v) 'STR)
     (setq s (vl-string-trim " \t" v))
     (if (= s "")
       nil
       (progn
         (setq n (distof s))
         (if n n 0.0)
       )
     )
    )
    (t nil)
  )
)

;; Whole number. `missing` is used when the property is absent or blank.
(defun lc:whole (v missing / n)
  (setq n (lc:real v))
  (cond
    ((null n) missing)
    ((>= n 0) (fix (+ n 0.5)))
    (t 0)
  )
)

(defun lc:get (vals name / a)
  (setq a (assoc name vals))
  (if a (cdr a) "")
)

;;; Attribute text on the insert. ATTRIB entities follow the INSERT until SEQEND.
(defun lc:attr (ename name / want e d hit)
  (setq want (strcase name)
        e (entnext ename)
        hit ""
  )
  (while (and e (setq d (entget e)) (= "ATTRIB" (cdr (assoc 0 d))))
    (if (and (= hit "") (= want (strcase (cdr (assoc 2 d)))))
      (setq hit (lc:disp (cdr (assoc 1 d))))
    )
    (setq e (entnext e))
  )
  hit
)

;;; Block attribute TAG, else dynamic property TAG.
(defun lc:tag (ename props / s)
  (setq s (lc:attr ename "TAG"))
  (if (= s "")
    (setq s (lc:disp (lc:raw (lc:find props "TAG"))))
  )
  s
)

(defun lc:grpkey (spec tag)
  (if (> (strlen tag) 0)
    (strcat tag "|" spec)
    spec
  )
)

(defun lc:join (parts sep / s p)
  (setq s "")
  (foreach p parts
    (if (and p (> (strlen p) 0))
      (setq s (if (= s "") p (strcat s sep p)))
    )
  )
  s
)

(defun lc:norm-size (s / u suf)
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

(defun lc:rank (awg / sizes i)
  (setq sizes '("14" "12" "10" "8" "6" "4" "3" "2" "1"
                "1/0" "2/0" "3/0" "4/0"
                "250" "300" "350" "400" "500" "600" "700" "750"
                "800" "900" "1000" "1250" "1500" "1750" "2000")
        i (vl-position (lc:norm-size awg) sizes)
  )
  (if i i 1000)
)

(defun lc:spec (vals / cond awg mat temp sets amp gnd gmat csize method phase ampstr wires)
  (setq cond (lc:get vals "CONDUCTORS")
        awg (lc:get vals "AWG")
        mat (lc:get vals "CONDUCTOR_MATERIAL")
        temp (lc:get vals "TEMP_RATING")
        sets (lc:get vals "SETS")
        amp (lc:get vals "AMPACITY")
        gnd (lc:get vals "GROUND_AWG")
        gmat (lc:get vals "GROUND_MATERIAL")
        csize (lc:get vals "CONDUIT_SIZE")
        method (lc:get vals "WIRING_METHOD")
        phase (lc:get vals "PHASE")
        ampstr (cond
                 ((= amp "") "")
                 ((wcmatch (strcase amp) "*A") amp)
                 (t (strcat amp "A"))
               )
        wires (lc:join (list (if (> (strlen cond) 0) (strcat cond " x " awg) awg) mat temp) " ")
  )
  (lc:join
    (list
      (if (> (strlen sets) 0)
        (strcat sets " set" (if (= sets "1") "" "s") " of " wires)
        wires
      )
      ampstr
      (if (> (strlen gnd) 0)
        (strcat "+ " gnd (if (> (strlen gmat) 0) (strcat " " gmat) "") " EGC")
        ""
      )
      (if (member (strcase csize) '("" "N/A"))
        method
        (lc:join (list csize method) " ")
      )
      phase
    )
    ", "
  )
)

;;; (spec rank length wires gnds tag vals), or nil when the block has no AWG.
(defun lc:read (ename / obj props awg cond sets gnd lenV len tag vals)
  (setq obj (vlax-ename->vla-object ename)
        props (lc:props obj)
        awg (lc:disp (lc:raw (lc:find props "AWG")))
  )
  (if (= awg "")
    nil
    (progn
      (setq cond (lc:raw (lc:find props "CONDUCTORS"))
            sets (lc:raw (lc:find props "SETS"))
            gnd (lc:disp (lc:raw (lc:find props "GROUND_AWG")))
            lenV (lc:real (lc:raw (lc:find props "LENGTH")))
            len (if lenV lenV 1.0)
            tag (lc:tag ename props)
            vals (list
                   (cons "CONDUCTORS" (lc:disp cond))
                   (cons "AWG" awg)
                   (cons "CONDUCTOR_MATERIAL" (lc:disp (lc:raw (lc:find props "CONDUCTOR_MATERIAL"))))
                   (cons "TEMP_RATING" (lc:disp (lc:raw (lc:find props "TEMP_RATING"))))
                   (cons "SETS" (lc:disp sets))
                   (cons "AMPACITY" (lc:disp (lc:raw (lc:find props "AMPACITY"))))
                   (cons "GROUND_AWG" gnd)
                   (cons "GROUND_MATERIAL" (lc:disp (lc:raw (lc:find props "GROUND_MATERIAL"))))
                   (cons "CONDUIT_SIZE" (lc:disp (lc:raw (lc:find props "CONDUIT_SIZE"))))
                   (cons "WIRING_METHOD" (lc:disp (lc:raw (lc:find props "WIRING_METHOD"))))
                   (cons "PHASE" (lc:disp (lc:raw (lc:find props "PHASE"))))
                 )
      )
      (list
        (lc:spec vals)
        (lc:rank awg)
        len
        (* (lc:whole cond 1) (lc:whole sets 1) len)
        (if (= gnd "") 0.0 (* (lc:whole sets 1) len))
        tag
        vals
      )
    )
  )
)

;;; group: (key spec rank qty length wires gnds tag vals)
(defun lc:tally (groups rec / hit k)
  (setq k (lc:grpkey (car rec) (nth 5 rec)))
  (if (setq hit (assoc k groups))
    (subst
      (list (car hit)
            (cadr hit)
            (caddr hit)
            (1+ (nth 3 hit))
            (+ (nth 4 hit) (nth 2 rec))
            (+ (nth 5 hit) (nth 3 rec))
            (+ (nth 6 hit) (nth 4 rec))
            (nth 7 hit)
            (nth 8 hit)
          )
      hit
      groups
    )
    (cons
      (list k (car rec) (cadr rec) 1 (nth 2 rec) (nth 3 rec) (nth 4 rec) (nth 5 rec) (nth 6 rec))
      groups
    )
  )
)

(defun lc:padl (s w)
  (while (< (strlen s) w)
    (setq s (strcat " " s))
  )
  s
)

(defun lc:colw (groups i head / m s)
  (setq m (strlen head))
  (foreach g groups
    (setq s (lc:numstr (nth i g)))
    (if (> (strlen s) m) (setq m (strlen s)))
  )
  m
)

(defun lc:colw-str (groups i head / m s)
  (setq m (strlen head))
  (foreach g groups
    (setq s (nth i g))
    (if (null s) (setq s ""))
    (if (> (strlen s) m) (setq m (strlen s)))
  )
  m
)

(defun lc:padr (s w)
  (while (< (strlen s) w)
    (setq s (strcat s " "))
  )
  s
)

(defun lc:line (g wq wl wt)
  (strcat
    (lc:padr (nth 7 g) wt) "  "
    (lc:padl (lc:numstr (nth 3 g)) wq) "  "
    (lc:padl (lc:numstr (nth 4 g)) wl) "  "
    (cadr g)
  )
)

(defun lc:digits-p (s)
  (and (= (type s) 'STR)
       (> (strlen s) 0)
       (vl-every '(lambda (c) (and (>= c 48) (<= c 57))) (vl-string->list s))
  )
)

;;; Blank, then 2 before 10, then other text.
(defun lc:tag-key (s)
  (cond
    ((or (null s) (= s "")) (list 0 0 ""))
    ((lc:digits-p s) (list 1 (atoi s) ""))
    (t (list 2 0 (strcase s)))
  )
)

(defun lc:tag< (a b / ka kb)
  (setq ka (lc:tag-key a)
        kb (lc:tag-key b)
  )
  (cond
    ((< (car ka) (car kb)) t)
    ((> (car ka) (car kb)) nil)
    ((< (cadr ka) (cadr kb)) t)
    ((> (cadr ka) (cadr kb)) nil)
    (t (< (caddr ka) (caddr kb)))
  )
)

(defun lc:lessp (a b)
  (cond
    ((lc:tag< (nth 7 a) (nth 7 b)) t)
    ((lc:tag< (nth 7 b) (nth 7 a)) nil)
    ((< (caddr a) (caddr b)) t)
    ((> (caddr a) (caddr b)) nil)
    (t (< (strcase (cadr a)) (strcase (cadr b))))
  )
)

;;; Inserts in one block definition, then inserts nested inside those blocks.
(defun lc:walk (bname seen found / e d sub)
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
                   sub (lc:walk (cdr (assoc 2 d)) seen found)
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

;;; Model space, every sheet, nested blocks, and xrefs. ssget on a layout
;;; only sees that sheet.
(defun lc:drawing-inserts (/ doc pair seen found)
  (setq seen nil
        found nil
        doc (vla-get-activedocument (vlax-get-acad-object))
        pair (lc:walk "*Model_Space" seen found)
        seen (car pair)
        found (cadr pair)
  )
  (vlax-for lay (vla-get-layouts doc)
    (setq pair (lc:walk (vla-get-name (vla-get-block lay)) seen found)
          seen (car pair)
          found (cadr pair)
    )
  )
  found
)

(defun lc:enames->ss (lst / ss e)
  (setq ss (ssadd))
  (foreach e lst
    (if e (ssadd e ss))
  )
  (if (and ss (> (sslength ss) 0)) ss nil)
)

;;; (ss groups skip picked). groups are sorted. ss is nil when no inserts
;;; were gathered. picked is T when a selection was active.
(defun lc:collect (/ picked ss i rec groups skip)
  (setq picked (and (setq picked (ssget "_I")) (> (sslength picked) 0))
        ss (if picked
             (ssget "_I" '((0 . "INSERT")))
             (lc:enames->ss (lc:drawing-inserts))
           )
        groups nil
        skip 0
        i 0
  )
  (if ss
    (repeat (sslength ss)
      (setq rec (vl-catch-all-apply 'lc:read (list (ssname ss i))))
      (cond
        ((vl-catch-all-error-p rec)
         (princ (strcat "\nConductor: " (vl-catch-all-error-message rec)))
         (setq skip (1+ skip))
        )
        ((null rec)
         (setq skip (1+ skip))
        )
        (t (setq groups (lc:tally groups rec)))
      )
      (setq i (1+ i))
    )
  )
  (if groups (setq groups (vl-sort groups 'lc:lessp)))
  (list ss groups skip (and picked t))
)

(defun lc:say-empty (res)
  (cond
    ((null (car res))
     (princ (if (cadddr res) "\nNo blocks in the selection." "\nNo blocks in the drawing."))
    )
    ((null (cadr res))
     (princ "\nNo conductor blocks found.")
    )
  )
  (if (and (car res) (> (caddr res) 0))
    (princ (strcat " " (itoa (caddr res)) " skipped."))
  )
)

(defun c:LISTCONDUCTORS (/ *error* res groups wq wl wt tq tl g)
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nLISTCONDUCTORS error: " msg))
    )
    (princ)
  )

  (setq res (lc:collect)
        groups (cadr res)
  )
  (if (null groups)
    (lc:say-empty res)
    (progn
      (setq wq (lc:colw groups 3 "QTY")
            wl (lc:colw groups 4 "LENGTH")
            wt (lc:colw-str groups 7 "TAG")
            tq 0
            tl 0.0
      )
      (princ "\nQTY is blocks. Missing LENGTH counts as 1.")
      (princ (strcat "\n"
                     (lc:padr "TAG" wt) "  "
                     (lc:padl "QTY" wq) "  "
                     (lc:padl "LENGTH" wl) "  "
                     "CONDUCTOR"
             )
      )
      (foreach g groups
        (princ (strcat "\n" (lc:line g wq wl wt)))
        (setq tq (+ tq (nth 3 g))
              tl (+ tl (nth 4 g))
        )
      )
      (princ (strcat "\n" (itoa (length groups)) " unique, "
                     (itoa tq) " block(s), length " (lc:numstr tl) "."
             )
      )
      (lc:say-empty res)
    )
  )
  (princ)
)

(princ "\nLISTCONDUCTORS loaded. Select conductor blocks, or run it with nothing selected to list the whole drawing.")
(princ)
