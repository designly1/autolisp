;;; ------------------------------------------------------------------------
;;; RENUMBERCONDUCTORS.lsp
;;;
;;; Command: RENUMBERCONDUCTORS
;;;   Gives every unique conductor spec one tag, written to attribute TAG
;;;   (or dynamic property TAG when the block has no TAG attribute).
;;;   Blocks that match on the spec share a number. LENGTH is not part of
;;;   the spec: it stays on each symbol. The current tag is replaced, so
;;;   matching specs are merged and different specs no longer share a tag.
;;;
;;;   Same blocks as LISTCONDUCTORS: the current selection, or the whole
;;;   drawing when nothing is selected. Blocks with no AWG are skipped.
;;;   Numbers follow the current tags, then wire size. 2 comes before 10.
;;;
;;;   Uses LISTCONDUCTORS if that command is already loaded. Otherwise it
;;;   loads LISTCONDUCTORS.lsp from this folder by full path. findfile is
;;;   not used; it only searches the AutoCAD support path.
;;; ------------------------------------------------------------------------

(vl-load-com)

(if *load-truename*
  (setq *rc-dir* (vl-filename-directory *load-truename*))
)

(defun rc:subr-p (sym)
  (and (boundp sym) (member (type (eval sym)) '(SUBR USUBR)))
)

(defun rc:dirs (/ acad p pos dirs)
  (setq dirs (list "C:\\Users\\jay.simons\\code\\autolisp"))
  (if (and (boundp '*rc-dir*) *rc-dir* (= (type *rc-dir*) 'STR) (> (strlen *rc-dir*) 0))
    (setq dirs (cons *rc-dir* dirs))
  )
  (if *load-truename*
    (setq dirs (cons (vl-filename-directory *load-truename*) dirs))
  )
  (setq acad (getenv "ACAD"))
  (while (and acad (> (strlen acad) 0))
    (if (setq pos (vl-string-search ";" acad))
      (setq p (substr acad 1 pos)
            acad (substr acad (+ pos 2))
      )
      (setq p acad
            acad ""
      )
    )
    (setq dirs (cons (vl-string-trim " \t" p) dirs))
  )
  dirs
)

(defun rc:ensure (/ dir path tried)
  (setq *rc-miss* nil)
  (if (and (rc:subr-p 'lc:read)
           (rc:subr-p 'lc:numstr)
           (rc:subr-p 'lc:props)
           (rc:subr-p 'lc:find)
           (rc:subr-p 'lc:padr)
           (rc:subr-p 'lc:padl)
           (rc:subr-p 'lc:say-empty)
           (rc:subr-p 'lc:drawing-inserts)
           (rc:subr-p 'lc:enames->ss)
      )
    t
    (progn
      (setq tried nil)
      (foreach dir (rc:dirs)
        (if (and (= (type dir) 'STR) (> (strlen dir) 0)
                 (not (rc:subr-p 'lc:drawing-inserts))
            )
          (progn
            (setq dir (vl-string-right-trim "\\/" dir))
            (foreach path (list
                            (strcat dir "\\LISTCONDUCTORS.lsp")
                            (strcat dir "/LISTCONDUCTORS.lsp")
                          )
              (if (not (rc:subr-p 'lc:drawing-inserts))
                (progn
                  (setq tried (cons path tried))
                  (vl-catch-all-apply 'load (list path nil))
                )
              )
            )
          )
        )
      )
      (if (and (rc:subr-p 'lc:read)
               (rc:subr-p 'lc:numstr)
               (rc:subr-p 'lc:props)
               (rc:subr-p 'lc:find)
               (rc:subr-p 'lc:padr)
               (rc:subr-p 'lc:padl)
               (rc:subr-p 'lc:say-empty)
               (rc:subr-p 'lc:drawing-inserts)
               (rc:subr-p 'lc:enames->ss)
          )
        t
        (progn
          (setq *rc-miss* tried)
          nil
        )
      )
    )
  )
)

(defun rc:digits-p (s)
  (and (= (type s) 'STR)
       (> (strlen s) 0)
       (vl-every '(lambda (c) (and (>= c 48) (<= c 57))) (vl-string->list s))
  )
)

;;; Blank, then 2 before 10, then other text.
(defun rc:tag-key (s)
  (cond
    ((or (null s) (= s "")) (list 0 0 ""))
    ((rc:digits-p s) (list 1 (atoi s) ""))
    (t (list 2 0 (strcase s)))
  )
)

(defun rc:tag< (a b / ka kb)
  (setq ka (rc:tag-key a)
        kb (rc:tag-key b)
  )
  (cond
    ((< (car ka) (car kb)) t)
    ((> (car ka) (car kb)) nil)
    ((< (cadr ka) (cadr kb)) t)
    ((> (cadr ka) (cadr kb)) nil)
    (t (< (caddr ka) (caddr kb)))
  )
)

;;; Prefer a real tag over a blank one, then the lower sort key.
(defun rc:tagmin (a b)
  (cond
    ((or (null a) (= a "")) b)
    ((or (null b) (= b "")) a)
    ((rc:tag< a b) a)
    (t b)
  )
)

;;; group: (spec rank mintag enames). Key is the spec, not the tag or length.
(defun rc:tally (groups en rec / spec tag hit)
  (setq spec (car rec)
        tag (nth 5 rec)
  )
  (if (setq hit (assoc spec groups))
    (subst
      (list spec
            (cadr hit)
            (rc:tagmin (caddr hit) tag)
            (cons en (cadddr hit))
      )
      hit
      groups
    )
    (cons (list spec (cadr rec) tag (list en)) groups)
  )
)

(defun rc:lessp (a b)
  (cond
    ((rc:tag< (caddr a) (caddr b)) t)
    ((rc:tag< (caddr b) (caddr a)) nil)
    ((< (cadr a) (cadr b)) t)
    ((> (cadr a) (cadr b)) nil)
    (t (< (strcase (car a)) (strcase (car b))))
  )
)

;;; (ss groups skip picked). groups are unsorted.
(defun rc:collect (/ picked ss i en rec groups skip)
  (setq picked (and (setq picked (ssget "_I")) (> (sslength picked) 0))
        ss (if picked
             (ssget "_I" '((0 . "INSERT")))
             (if (rc:subr-p 'lc:drawing-inserts)
               (lc:enames->ss (lc:drawing-inserts))
               (ssget "_X" '((0 . "INSERT")))
             )
           )
        groups nil
        skip 0
        i 0
  )
  (if ss
    (repeat (sslength ss)
      (setq en (ssname ss i)
            rec (vl-catch-all-apply 'lc:read (list en))
      )
      (cond
        ((vl-catch-all-error-p rec)
         (princ (strcat "\nConductor: " (vl-catch-all-error-message rec)))
         (setq skip (1+ skip))
        )
        ((null rec)
         (setq skip (1+ skip))
        )
        (t (setq groups (rc:tally groups en rec)))
      )
      (setq i (1+ i))
    )
  )
  (list ss groups skip (and picked t))
)

(defun rc:set-tag (ename value / obj atts a p ok)
  (setq obj (vlax-ename->vla-object ename)
        atts (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes))
        ok nil
  )
  (if (not (vl-catch-all-error-p atts))
    (foreach a atts
      (if (and (= "TAG" (strcase (vla-get-tagstring a)))
               (not (vl-catch-all-error-p
                      (vl-catch-all-apply 'vla-put-textstring (list a value))
                    )
               )
          )
        (setq ok t)
      )
    )
  )
  (setq p (lc:find (lc:props obj) "TAG"))
  (if (and p
           (not (vl-catch-all-error-p
                  (vl-catch-all-apply 'vla-put-value (list p value))
                )
           )
      )
    (setq ok t)
  )
  (if ok (vl-catch-all-apply 'vla-update (list obj)))
  ok
)

(defun c:RENUMBERCONDUCTORS (/ *error* doc res groups g n rows en wrote miss wt wq path)
  (defun *error* (msg)
    (if doc (vla-endundomark doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nRENUMBERCONDUCTORS error: " msg))
    )
    (princ)
  )

  (cond
    ((not (rc:ensure))
     (princ "\nRENUMBERCONDUCTORS: could not load LISTCONDUCTORS.")
     (foreach path *rc-miss*
       (princ (strcat "\n  " path))
     )
    )
    (t
     (setq res (rc:collect)
           groups (cadr res)
     )
     (cond
       ((null groups)
        (lc:say-empty res)
       )
       (t
        (setq groups (vl-sort groups 'rc:lessp)
              n 0
              rows nil
              wrote 0
              miss 0
        )
        (setq doc (vla-get-activedocument (vlax-get-acad-object)))
        (vla-startundomark doc)
        (foreach g groups
          (setq n (1+ n))
          (foreach en (cadddr g)
            (if (rc:set-tag en (itoa n))
              (setq wrote (1+ wrote))
              (setq miss (1+ miss))
            )
          )
          (setq rows (cons (list (itoa n) (length (cadddr g)) (car g)) rows))
        )
        (vla-endundomark doc)
        (setq doc nil
              rows (reverse rows)
              wt (strlen "TAG")
              wq (strlen "QTY")
        )
        (foreach g rows
          (if (> (strlen (car g)) wt) (setq wt (strlen (car g))))
          (if (> (strlen (lc:numstr (cadr g))) wq) (setq wq (strlen (lc:numstr (cadr g)))))
        )
        (princ "\nLENGTH stays on the symbol. Same spec shares a tag.")
        (princ (strcat "\n"
                       (lc:padr "TAG" wt) "  "
                       (lc:padl "QTY" wq) "  "
                       "CONDUCTOR"
               )
        )
        (foreach g rows
          (princ (strcat "\n"
                         (lc:padr (car g) wt) "  "
                         (lc:padl (lc:numstr (cadr g)) wq) "  "
                         (caddr g)
                 )
          )
        )
        (princ (strcat "\n" (itoa (length rows)) " unique, "
                       (itoa wrote) " block(s) tagged."
               )
        )
        (if (> miss 0)
          (princ (strcat " " (itoa miss) " had no TAG."))
        )
        (if (and (car res) (> (caddr res) 0))
          (princ (strcat " " (itoa (caddr res)) " skipped."))
        )
       )
     )
    )
  )
  (princ)
)

(rc:ensure)

(princ "\nRENUMBERCONDUCTORS loaded. Select conductor blocks, or run it with nothing selected to renumber the whole drawing.")
(princ)
