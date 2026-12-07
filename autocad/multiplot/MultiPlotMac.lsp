;;; MultiPlot(다중플롯) for Mac.lsp
;;; AutoCAD 2026 for Mac. APPLOAD, then run PPP.
;;; Register one representative border per name. Every matching insertion is a sheet.
;;; The settings and registered names are kept in the current AutoCAD profile.
;;; AutoCAD displays the dialogs and plots each sheet to an individual PDF.
;;; DWG sources are not saved by plotting. Plot_Box and layout creation edit the current DWG.

(setq mpm:worker-code
  '(progn
    (defun mpm:box (points / xs ys)
      (setq xs (mapcar 'car points)
            ys (mapcar 'cadr points))
      (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys))
    )

    (defun mpm:width (box) (- (nth 2 box) (car box)))
    (defun mpm:height (box) (- (nth 3 box) (cadr box)))

    (defun mpm:poly-points (entity data / elevation vertices item point tag normal)
      (setq normal (cond ((mpm:get 210 data)) ('(0.0 0.0 1.0))))
      (cond
        ((= (mpm:get 0 data) "LWPOLYLINE")
         (if (not (vl-some '(lambda (p) (and (= 42 (car p)) (not (equal (cdr p) 0.0 1e-10)))) data))
           (progn
             (setq elevation (mpm:get 38 data))
             (foreach tag data
               (if (= 10 (car tag))
                 (setq vertices (cons (trans (list (cadr tag) (caddr tag) (if elevation elevation 0.0)) normal 0) vertices))
               )
             )
             (reverse vertices)
           )
         )
        )
        ((and (= (mpm:get 0 data) "POLYLINE") (= 0 (logand (mpm:get 70 data) 126)))
         (setq item (entnext entity)
               elevation (caddr (mpm:get 10 data)))
         (while (and item (= "VERTEX" (mpm:get 0 (setq tag (entget item)))))
           (setq point (mpm:get 10 tag))
           (if (equal (if (mpm:get 42 tag) (mpm:get 42 tag) 0.0) 0.0 1e-10)
             (setq vertices (cons (trans (list (car point) (cadr point) (if elevation elevation 0.0)) normal 0) vertices)
                   item (entnext item))
             (setq vertices nil item nil)
           )
         )
         (reverse vertices)
        )
      )
    )

    (defun mpm:closed-points (entity / data flags points)
      (setq data (entget entity) flags (mpm:get 70 data))
      (if (and flags (= 1 (logand flags 1)))
        (progn
          (setq points (mpm:poly-points entity data))
          (if (and (= (length points) 5) (equal (car points) (last points) 1e-6))
            (setq points (reverse (cdr (reverse points))))
          )
          (if (= (length points) 4) points)
        )
      )
    )

    (defun mpm:rectangle (points / box previous valid point same-x same-y)
      (if (= 4 (length points))
        (progn
          (setq box (mpm:box points) previous (last points) valid T)
          (foreach point points
            (setq same-x (equal (car point) (car previous) 1e-6)
                  same-y (equal (cadr point) (cadr previous) 1e-6))
            (if (or (eq same-x same-y) (not (equal (caddr point) (caddr previous) 1e-6)))
              (setq valid nil)
            )
            (setq previous point)
          )
          (if (and valid (> (mpm:width box) 1e-6) (> (mpm:height box) 1e-6)
                   (not (equal (car points) (caddr points) 1e-6))
                   (not (equal (cadr points) (cadddr points) 1e-6)))
            box
          )
        )
      )
    )

    (defun mpm:before (a b)
      (cond ((/= (nth 3 a) (nth 3 b)) (> (nth 3 a) (nth 3 b)))
            ((/= (car a) (car b)) (< (car a) (car b)))
            ((/= (cadr a) (cadr b)) (> (cadr a) (cadr b)))
            (T (< (nth 2 a) (nth 2 b))))
    )

    (defun mpm:outer-boxes (boxes / box result)
      (foreach box boxes
        (if (not (vl-some
                   '(lambda (outer)
                      (and (not (equal box outer 1e-6)) (<= (car outer) (car box))
                           (<= (cadr outer) (cadr box)) (>= (nth 2 outer) (nth 2 box))
                           (>= (nth 3 outer) (nth 3 box)))) boxes))
          (setq result (cons box result))
        )
      )
      (vl-sort result 'mpm:before)
    )

    (defun mpm:pad (index / label)
      (setq label (itoa index))
      (while (< (strlen label) 3) (setq label (strcat "0" label)))
      label
    )

    (defun mpm:get (key data)
      (cdr (assoc key data))
    )

    (defun mpm:put (key value data / item)
      (setq item (assoc key data))
      (if item (subst (cons key value) item data) (cons (cons key value) data))
    )

    (defun mpm:join (parts separator / result part)
      (if parts
        (progn
          (setq result (car parts))
          (foreach part (cdr parts) (setq result (strcat result separator part)))
          result)
        "")
    )

    (defun mpm:split (value separator / start next result)
      (setq start 0)
      (while (setq next (vl-string-search separator value start))
        (setq result (cons (substr value (1+ start) (- next start)) result)
              start (+ next (strlen separator))))
      (reverse (cons (substr value (1+ start)) result))
    )

    (defun mpm:trim (value)
      (vl-string-trim (strcat " " (chr 9) (chr 10) (chr 13) (chr 34)) (if value value ""))
    )

    (defun mpm:prefix-p (prefix value)
      (and value (= (strcase prefix) (strcase (substr value 1 (strlen prefix)))))
    )

    (defun mpm:nonblank (value)
      (and value (/= (mpm:trim value) ""))
    )

    (defun mpm:points (box)
      (list (list (car box) (cadr box) 0.0) (list (caddr box) (cadddr box) 0.0))
    )

    (defun mpm:valid-box-p (box)
      (and box (> (mpm:width box) 1e-6) (> (mpm:height box) 1e-6))
    )

    (defun mpm:area (box)
      (if box (* (mpm:width box) (mpm:height box)) 0.0)
    )

    (defun mpm:effective-name (data / raw block record ext handle source)
      (setq raw (mpm:get 2 data))
      (if (and (mpm:prefix-p "*" raw)
               (setq block (tblobjname "BLOCK" raw))
               (setq record (mpm:get 330 (entget block)))
               (setq ext (cadr (assoc -3 (entget record '("AcDbBlockRepBTag")))))
               (setq handle (mpm:get 1005 (cdr ext)))
               (setq source (handent handle)))
        (cond ((mpm:get 2 (entget source))) (raw))
        raw)
    )

    (defun mpm:insert-transform (data / def normal position origin angle sx sy)
      (setq def (tblsearch "BLOCK" (mpm:get 2 data))
            normal (cond ((mpm:get 210 data)) ('(0.0 0.0 1.0)))
            position (trans (mpm:get 10 data) normal 0)
            origin (mpm:get 10 def)
            angle (cond ((mpm:get 50 data)) (0.0))
            sx (cond ((mpm:get 41 data)) (1.0))
            sy (cond ((mpm:get 42 data)) (1.0)))
      (if (and origin position (equal normal '(0.0 0.0 1.0) 1e-8)
               (> (abs sx) 1e-10) (> (abs sy) 1e-10)
               (<= (cond ((mpm:get 70 data)) (1)) 1)
               (<= (cond ((mpm:get 71 data)) (1)) 1))
        (list origin position (cos angle) (sin angle) sx sy))
    )

    (defun mpm:to-world (point xf / base offset x y)
      (setq base (car xf) offset (cadr xf)
            x (* (nth 4 xf) (- (car point) (car base)))
            y (* (nth 5 xf) (- (cadr point) (cadr base))))
      (list (+ (car offset) (- (* x (nth 2 xf)) (* y (nth 3 xf))))
            (+ (cadr offset) (+ (* x (nth 3 xf)) (* y (nth 2 xf))))
            (+ (caddr offset) (- (cond ((caddr point)) (0.0)) (caddr base))))
    )

    (defun mpm:to-local (point xf / base offset x y)
      (setq base (car xf) offset (cadr xf) x (- (car point) (car offset)) y (- (cadr point) (cadr offset)))
      (list (+ (car base) (/ (+ (* x (nth 2 xf)) (* y (nth 3 xf))) (nth 4 xf)))
            (+ (cadr base) (/ (- (* y (nth 2 xf)) (* x (nth 3 xf))) (nth 5 xf)))
            (caddr base))
    )

    (defun mpm:corners (box / x0 y0 x1 y1)
      (setq x0 (car box) y0 (cadr box) x1 (caddr box) y1 (cadddr box))
      (list (list x0 y0 0.0) (list x1 y0 0.0) (list x1 y1 0.0) (list x0 y1 0.0))
    )

    (defun mpm:line-ring (segments / box corners previous edge found valid)
      (if (>= (length segments) 4)
        (progn
          (setq box (mpm:box (apply 'append segments)) corners (mpm:corners box)
                previous (last corners) valid (mpm:valid-box-p box))
          (foreach edge corners
            (setq found
              (vl-some
                '(lambda (line)
                   (or (and (equal (car line) edge 1e-6) (equal (cadr line) previous 1e-6))
                       (and (equal (cadr line) edge 1e-6) (equal (car line) previous 1e-6))))
                segments))
            (setq valid (and valid found) previous edge))
          (if valid box)))
    )

    (defun mpm:block-shapes (raw visited / def item data kind points xform boxes lines nested best)
      (if (and (not (member raw visited)) (< (length visited) 8)
               (setq def (tblsearch "BLOCK" raw)))
        (progn
          (setq item (mpm:get -2 def))
          (while (and item (/= "ENDBLK" (setq kind (mpm:get 0 (setq data (entget item))))))
            (cond
              ((member kind '("LWPOLYLINE" "POLYLINE"))
               (if (setq points (mpm:closed-points item)) (setq boxes (cons points boxes))))
              ((= kind "LINE")
               (setq points (mapcar '(lambda (p) (list (car p) (cadr p) 0.0)) (list (mpm:get 10 data) (mpm:get 11 data))))
               (setq lines (cons points lines)))
              ((and (= kind "INSERT") (setq xform (mpm:insert-transform data)))
               (foreach nested (mpm:block-shapes (mpm:get 2 data) (cons raw visited))
                 (setq boxes (cons (mapcar '(lambda (p) (mpm:to-world p xform)) nested) boxes)))))
            (setq item (entnext item)))
          (if (setq best (mpm:line-ring lines)) (setq boxes (cons (mpm:corners best) boxes)))
          boxes))
    )

    (defun mpm:block-window (data / transform raw cached shapes points box largest)
      (if (setq transform (mpm:insert-transform data))
        (progn
          (setq raw (mpm:get 2 data) cached (assoc raw mpm:geometry-cache))
          (if cached (setq shapes (cdr cached))
            (setq shapes (mpm:block-shapes raw nil)
                  mpm:geometry-cache (cons (cons raw shapes) mpm:geometry-cache)))
          (foreach points shapes
            (setq box (mpm:rectangle (mapcar '(lambda (p) (mpm:to-world p transform)) points)))
            (if (> (mpm:area box) (mpm:area largest)) (setq largest box)))
          largest))
    )

    (defun mpm:entity-box (entity data)
      (if (= "INSERT" (mpm:get 0 data)) (mpm:block-window data)
        (mpm:rectangle (mpm:closed-points entity)))
    )

    (defun mpm:visible-p (data / layer flags color)
      (setq layer (tblsearch "LAYER" (mpm:get 8 data)) flags (mpm:get 70 layer) color (mpm:get 62 layer))
      (and (not (equal (mpm:get 60 data) 1))
           (or (not flags) (= 0 (logand 1 flags)))
           (or (not color) (> color 0)))
    )

    (defun mpm:frame (box tab entity / data name)
      (if entity (setq data (entget entity)))
      (if (= "INSERT" (mpm:get 0 data)) (setq name (mpm:effective-name data)))
      (list (cons 'box box) (cons 'tab tab) (cons 'entity entity)
            (cons 'handle (mpm:get 5 data)) (cons 'name name))
    )

    (defun mpm:registered-p (name registry)
      (and name (assoc (strcase name) registry))
    )

    (defun mpm:source-frames (source names tabs omit-hidden / mpm:geometry-cache selected index entity data tab name box frames)
      (setq selected
        (ssget "_X" (if (= source "Box") '((0 . "LWPOLYLINE,POLYLINE"))
                       '((0 . "INSERT")))))
      (if selected
        (progn
          (setq index 0.0)
          (repeat (sslength selected)
            (setq entity (ssname selected index) index (1+ index) data (entget entity)
                  tab (mpm:get 410 data))
            (if (and (member tab tabs)
                     (or (not omit-hidden) (mpm:visible-p data))
                     (if (= source "Box") (mpm:prefix-p "PLOT_BOX" (mpm:get 8 data))
                       (progn (setq name (mpm:effective-name data)) (mpm:registered-p name names)))
                     (setq box (if (= source "Box") (mpm:entity-box entity data) (mpm:registered-window data names))))
              (setq frames (cons (mpm:frame box tab entity) frames))))))
      (reverse frames)
    )

    (defun mpm:bounds-for-tab (tab / prior lower upper box)
      (setq prior (getvar "CTAB"))
      (if (/= prior tab) (setvar "CTAB" tab))
      (setq lower (getvar (if (= tab "Model") "EXTMIN" "PEXTMIN"))
            upper (getvar (if (= tab "Model") "EXTMAX" "PEXTMAX")))
      (if (/= prior tab) (setvar "CTAB" prior))
      (if (and lower upper
               (< (car lower) (car upper)) (< (cadr lower) (cadr upper))
               (setq box (mpm:box (list lower upper)))
               (mpm:valid-box-p box))
        box)
    )

    (defun mpm:all-frames (config names / source tabs result tab box found)
      (setq source (mpm:get 'source config) tabs (mpm:get 'tabs config))
      (if (member source '("Block" "Box"))
        (setq result (mpm:source-frames source names tabs (mpm:get 'omit-hidden config))))
      (foreach tab tabs
        (setq found (vl-some '(lambda (frame) (= tab (mpm:get 'tab frame))) result))
        (if (and (not found) (or (= source "Extents")
                                (and (/= tab "Model") (not (mpm:get 'inside-layout config))))
                 (setq box (mpm:bounds-for-tab tab)))
          (setq result (cons (mpm:frame box tab nil) result))))
      result
    )

    (defun mpm:attr-values (entity / item data entry result)
      (if (and entity (= 1 (mpm:get 66 (entget entity))))
        (progn
          (setq item (entnext entity))
          (while (and item (= (mpm:get 0 (setq data (entget item))) "ATTRIB"))
            (setq entry (cons (strcase (mpm:get 2 data)) (mpm:get 1 data))
                  result (cons entry result) item (entnext item)))))
      (reverse result)
    )

    (defun mpm:text-content (data / tag pieces result)
      (foreach tag data
        (if (= (car tag) 3) (setq pieces (cons (cdr tag) pieces))))
      (setq result (strcat (mpm:join (reverse pieces) "") (cond ((mpm:get 1 data)) (""))))
      (if (= (mpm:get 0 data) "MTEXT")
        (vl-string-translate "{}" "  " result)
        result)
    )

    (defun mpm:text-point (data / kind x y)
      (setq kind (mpm:get 0 data) x (mpm:get 72 data) y (mpm:get 73 data))
      (if (and (= kind "TEXT") (or (and x (/= x 0)) (and y (/= y 0))) (mpm:get 11 data))
        (mpm:get 11 data) (mpm:get 10 data))
    )

    (defun mpm:tab-texts (tab / selected index entity data point result)
      (setq selected (ssget "_X" (list '(0 . "TEXT,MTEXT") (cons 410 (mpm:escape-pattern tab)))))
      (if selected
        (progn
          (setq index 0.0)
          (repeat (sslength selected)
            (setq entity (ssname selected index) index (1+ index) data (entget entity)
                  point (mpm:text-point data))
            (if point (setq result (cons (list point (mpm:text-content data) data) result))))))
      result
    )

    (defun mpm:child-texts (entity / insert block transform item data kind point result)
      (if (and entity (setq insert (entget entity))
               (setq transform (mpm:insert-transform insert))
               (setq block (tblsearch "BLOCK" (mpm:get 2 insert))))
        (progn
          (setq item (mpm:get -2 block))
          (while (and item (/= "ENDBLK" (setq kind (mpm:get 0 (setq data (entget item))))))
            (if (and (member kind '("TEXT" "MTEXT")) (setq point (mpm:text-point data)))
              (setq result (cons (list (mpm:to-world point transform) (mpm:text-content data) nil) result)))
            (setq item (entnext item)))
          (if (= 1 (mpm:get 66 insert))
            (progn
              (setq item (entnext entity))
              (while (and item (= "ATTRIB" (mpm:get 0 (setq data (entget item)))))
                (if (setq point (mpm:text-point data))
                  (setq result (cons (list point (mpm:text-content data) data) result)))
                (setq item (entnext item)))))))
      result
    )

    (defun mpm:inside-p (point box)
      (and point (<= (car box) (car point) (caddr box)) (<= (cadr box) (cadr point) (cadddr box)))
    )

    (defun mpm:text-in-zone-p (entry box / point bounds)
      (setq point (car entry))
      (or (mpm:inside-p point box)
          (and (caddr entry) (setq bounds (textbox (caddr entry)))
               (<= (+ (car point) (caar bounds)) (caddr box))
               (>= (+ (car point) (caadr bounds)) (car box))
               (<= (+ (cadr point) (cadar bounds)) (cadddr box))
               (>= (+ (cadr point) (cadadr bounds)) (cadr box))))
    )

    (defun mpm:zone-text (local transform texts tolerance separator / box items line previous rows pos value)
      (if local
        (progn
          (setq box (mpm:box (mapcar '(lambda (p) (mpm:to-world p transform)) (mpm:corners local))))
          (foreach item texts
            (if (and (mpm:nonblank (cadr item)) (mpm:text-in-zone-p item box))
              (setq items (cons item items))))
          (setq items (mapcar '(lambda (index) (nth index items))
                       (vl-sort-i items '(lambda (a b) (> (cadar a) (cadar b))))))
          (foreach item items
            (setq pos (cadar item))
            (if (and previous (> (abs (- previous pos)) tolerance))
              (setq rows (cons line rows) line nil previous nil))
            (if (not previous) (setq previous pos))
            (setq line (cons item line)))
          (if line (setq rows (cons line rows)))
          (mpm:join
            (mapcar '(lambda (row)
                       (mpm:join
                         (mapcar '(lambda (index) (cadr (nth index row)))
                            (vl-sort-i row '(lambda (a b) (< (caar a) (caar b)))))
                         " "))
                    (reverse rows))
            separator)))
    )

    (defun mpm:escape-pattern (literal / i char escaped)
      (setq i 1 escaped "")
      (repeat (strlen literal)
        (setq char (substr literal i 1) i (1+ i))
        (setq escaped (strcat escaped (if (wcmatch char "[~A-Za-z0-9_]") (strcat "`" char) char))))
      escaped
    )

    (defun mpm:meta (frame templates config / name template entity fields values xf texts attrs tab cache tolerance)
      (setq name (mpm:get 'name frame) entity (mpm:get 'entity frame))
      (if (and name (setq template (mpm:get (strcase name) templates)))
        (progn
          (setq fields (mpm:get 'fields template))
          (cond
            ((= "Attr" (mpm:get 'kind template))
             (setq attrs (mpm:attr-values entity)
                   values (mapcar '(lambda (tag) (if tag (mpm:get tag attrs))) fields)))
            ((setq xf (mpm:insert-transform (entget entity)))
             (setq tab (mpm:get 'tab frame) cache (assoc tab mpm:text-cache))
             (if (not cache) (setq cache (cons tab (mpm:tab-texts tab)) mpm:text-cache (cons cache mpm:text-cache)))
             (setq texts (append (cdr cache) (mpm:child-texts entity))
                   tolerance (* (max (abs (nth 4 xf)) (abs (nth 5 xf))) (mpm:get 'text-tol config)))
             (setq values (mapcar '(lambda (zone) (mpm:zone-text zone xf texts tolerance (mpm:get 'row-sep config))) fields))))
          (mapcar 'cons '(title number scale rev) values)))
    )

    (defun mpm:map-meta (frames templates config / mpm:text-cache)
      (mapcar '(lambda (frame) (mpm:put 'meta (if (mpm:get 'extract config) (mpm:meta frame templates config)) frame)) frames)
    )

    (defun mpm:anchor (frame corner / box)
      (setq box (mpm:get 'box frame))
      (list (nth (if (member corner '("TR" "BR")) 2 0) box)
            (nth (if (member corner '("TL" "TR")) 3 1) box))
    )

    (defun mpm:spatial-sort (frames config / corner order vertical signx signy tol indexed point primary secondary groups group baseline sorted step frame item)
      (setq order (mpm:get 'order config)
            corner (if (= order "SnakeColumns") "TL" (mpm:get 'corner config))
            vertical (member order '("Columns" "SnakeColumns"))
            signx (if (member corner '("TR" "BR")) -1.0 1.0)
            signy (if (member corner '("TL" "TR")) -1.0 1.0)
            tol (/ (mpm:get 'sort-tol config) (mpm:get 'model-mm config)))
      (foreach frame frames
        (setq point (mpm:anchor frame corner)
              primary (if vertical (* signx (car point)) (* signy (cadr point)))
              secondary (if vertical (* signy (cadr point)) (* signx (car point))))
        (setq indexed (cons (list primary secondary frame) indexed)))
      (setq indexed (reverse indexed)
            indexed (mapcar '(lambda (index) (nth index indexed))
                      (vl-sort-i indexed '(lambda (a b) (< (car a) (car b))))))
      (foreach item indexed
        (if (and baseline (> (- (car item) baseline) tol))
          (setq groups (cons (reverse group) groups) group nil baseline nil))
        (if (not baseline) (setq baseline (car item)))
        (setq group (cons item group)))
      (if group (setq groups (cons (reverse group) groups)))
      (setq step 0)
      (foreach group (reverse groups)
        (setq group (mapcar '(lambda (index) (caddr (nth index group)))
                      (vl-sort-i group '(lambda (a b) (< (cadr a) (cadr b))))))
        (if (and (= order "SnakeRows") (= 1 (rem step 2))) (setq group (reverse group)))
        (setq sorted (append sorted group) step (1+ step)))
      sorted
    )

    (defun mpm:sheet-number (frame)
      (strcase (cond ((mpm:get 'number (mpm:get 'meta frame))) ("")))
    )

    (defun mpm:sorted-frames (frames config / order source sorted tab group)
      (setq order (mpm:get 'order config) source (mpm:get 'source config))
      (cond
        ((or (= order "Selection") (= source "Window")) (setq sorted frames))
        ((= order "Number")
         (setq sorted
           (mapcar '(lambda (index) (nth index frames))
             (vl-sort-i frames '(lambda (a b) (< (mpm:sheet-number a) (mpm:sheet-number b)))))))
        (T
         (foreach tab (mpm:get 'tabs config)
           (setq group (vl-remove-if-not '(lambda (frame) (= tab (mpm:get 'tab frame))) frames)
                 sorted (append sorted (mpm:spatial-sort group config))))))
      (if (mpm:get 'reverse config) (reverse sorted) sorted)
    )

    (defun mpm:paper-table ()
      '(("A0" 841.0 1189.0 "ISO full bleed A0 (841.00 x 1189.00 MM)")
        ("A1" 594.0 841.0 "ISO full bleed A1 (594.00 x 841.00 MM)")
        ("A2" 420.0 594.0 "ISO full bleed A2 (420.00 x 594.00 MM)")
        ("A3" 297.0 420.0 "ISO full bleed A3 (297.00 x 420.00 MM)")
        ("A4" 210.0 297.0 "ISO full bleed A4 (210.00 x 297.00 MM)")
        ("A5" 148.0 210.0 "ISO full bleed A5 (148.00 x 210.00 MM)")
        ("B0" 1000.0 1414.0 "ISO full bleed B0 (1000.00 x 1414.00 MM)")
        ("B1" 707.0 1000.0 "ISO full bleed B1 (707.00 x 1000.00 MM)")
        ("B2" 500.0 707.0 "ISO full bleed B2 (500.00 x 707.00 MM)")
        ("B3" 353.0 500.0 "ISO full bleed B3 (353.00 x 500.00 MM)")
        ("B4" 250.0 353.0 "ISO full bleed B4 (250.00 x 353.00 MM)")
        ("B5" 176.0 250.0 "ISO full bleed B5 (176.00 x 250.00 MM)")
        ("ANSI A" 215.9 279.4 "ANSI full bleed A (8.50 x 11.00 Inches)")
        ("ANSI B" 279.4 431.8 "ANSI full bleed B (11.00 x 17.00 Inches)")
        ("ANSI C" 431.8 558.8 "ANSI full bleed C (17.00 x 22.00 Inches)")
        ("ANSI D" 558.8 863.6 "ANSI full bleed D (22.00 x 34.00 Inches)")
        ("ANSI E" 863.6 1117.6 "ANSI full bleed E (34.00 x 44.00 Inches)"))
    )

    (defun mpm:plot-folders (/ root setting home dirs)
      (setq root (getvar "ROAMABLEROOTPREFIX") setting (getenv "PrinterConfigDir") home (getenv "HOME")
            dirs (list setting
                       (if root (strcat (vl-string-right-trim "/" root) "/Plotters"))
                       (if home (strcat home "/Library/Application Support/Autodesk/AutoCAD 2026/R25.1/roaming/@ko@/Plotters"))
                       (if home (strcat home "/Library/Application Support/Autodesk/AutoCAD 2026/R25.1/roaming/@en@/Plotters"))))
      (vl-remove-if-not '(lambda (folder) (and folder (vl-file-directory-p folder))) dirs)
    )

    (defun mpm:devices (/ settings dir file)
      (setq settings '("AutoCAD PDF (General Documentation).pc3" "AutoCAD PDF (High Quality Print).pc3"
                       "AutoCAD PDF (Smallest File).pc3" "AutoCAD PDF (Web and Mobile).pc3" "DWG To PDF.pc3"))
      (foreach dir (mpm:plot-folders)
        (foreach file (vl-directory-files dir "*.pc3" 1)
          (if (and (wcmatch (strcase file) "*PDF*") (not (member file settings)))
            (setq settings (append settings (list file))))))
      settings
    )

    (defun mpm:mm-per-unit (code)
      (cond
        ((= code "mm") 1.0) ((= code "m") 1000.0) ((= code "cm") 10.0)
        ((= code "in") 25.4)
        (T (cond ((cdr (assoc (getvar "INSUNITS") '((1 . 25.4) (2 . 304.8) (4 . 1.0) (5 . 10.0) (6 . 1000.0)
                                                           (7 . 1000000.0) (10 . 914.4))))) (1.0))))
    )

    (defun mpm:scale-number (value / text)
      (setq text (mpm:trim value))
      (cond
        ((or (mpm:prefix-p "1:" text) (mpm:prefix-p "1/" text)) (distof (substr text 3) 2))
        ((mpm:nonblank text) (distof text 2)))
    )

    (defun mpm:landscape-p (direction frame-width frame-height paper-width paper-height)
      (cond
        ((= "Landscape" direction) T)
        ((= "Portrait" direction) nil)
        ((equal frame-width frame-height 1e-8) (> paper-width paper-height))
        (T (> frame-width frame-height)))
    )

    (defun mpm:sheet-spec (frame config / box paper model direction wide w h fw fh short-side long-side ratio auto denominator fixed override meta)
      (setq box (mpm:get 'box frame) model (= "Model" (mpm:get 'tab frame))
            override (mpm:get 'override frame)
            paper (cond ((mpm:get 'paper override)) ((mpm:get 'paper config)))
            direction (cond ((mpm:get 'direction override)) ((mpm:get 'direction config)))
            fw (mpm:width box) fh (mpm:height box)
            wide (mpm:landscape-p direction fw fh (cadr paper) (caddr paper))
            short-side (min (cadr paper) (caddr paper)) long-side (max (cadr paper) (caddr paper))
            w (if wide long-side short-side) h (if wide short-side long-side)
            ratio (if model (mpm:get 'model-mm config) 1.0)
            auto (max (/ (* ratio fw) w) (/ (* ratio fh) h))
            fixed (cond ((mpm:get 'scale-mode override)) ((mpm:get 'scale-mode config))))
      (cond
        ((= fixed "Fixed") (setq denominator (cond ((mpm:get 'denominator override)) ((mpm:get 'denominator config)))))
        ((= fixed "Auto")
         (setq meta (mpm:scale-number (mpm:get 'scale (mpm:get 'meta frame))))
         (if (and meta (>= meta (* auto 0.9999)) (> meta 0.0)) (setq auto meta))
         (setq denominator (/ auto (mpm:get 'adjust config)))))
      (list (cons 'paper paper) (cons 'wide wide) (cons 'denominator denominator) (cons 'auto auto) (cons 'unit ratio)
            (cons 'fits (or (not denominator) (>= denominator (* auto 0.9999)) (= fixed "Auto"))))
    )

    (defun mpm:layout-data (tab / dictionary)
      (if (setq dictionary (mpm:get -1 (dictsearch (namedobjdict) "ACAD_LAYOUT")))
        (dictsearch dictionary tab))
    )

    (defun mpm:plot-style (config tab / selected ext)
      (setq selected (mpm:get 'style config))
      (if (or (not (mpm:nonblank selected)) (mpm:get 'original-style config)
              (and (/= tab "Model") (not (mpm:get 'apply-layout config))))
        (setq selected (mpm:get 7 (mpm:layout-data tab))))
      (if (not (mpm:nonblank selected)) (setq selected "."))
      (setq ext (strcase (cond ((vl-filename-extension selected)) (""))))
      (if (or (= selected ".") (= ext (if (= 1 (getvar "PSTYLEMODE")) ".CTB" ".STB"))) selected)
    )

    (defun mpm:safe-name (value / chars char result i)
      (setq chars "<>:/\\|?*" i 1 result "")
      (if value
        (repeat (strlen value)
          (setq char (substr value i 1) i (1+ i)
                result (strcat result
                  (if (or (< (ascii char) 32) (= char (chr 34)) (vl-string-search char chars)) "_" char)))))
      (vl-string-trim " ." result)
    )

    (defun mpm:name-spaces (text mode)
      (cond
        ((= mode "Remove") (mpm:join (mpm:split text " ") ""))
        ((= mode "Underscore") (vl-string-translate " " "_" text))
        ((= mode "Dash") (vl-string-translate " " "-" text))
        (T text))
    )

    (defun mpm:filename (frame config base index / metadata title number revision prefix suffix value)
      (setq metadata (mpm:get 'meta frame)
            title (mpm:get 'title metadata) number (mpm:get 'number metadata) revision (mpm:get 'rev metadata)
            prefix (mpm:get 'prefix config) suffix (mpm:get 'suffix config))
      (if (vl-string-search "%d" suffix)
        (setq suffix (vl-string-subst (menucmd "M=$(edtime,$(getvar,date),YYYYMODD-HHMM)") "%d" suffix)))
      (if (or (mpm:nonblank title) (mpm:nonblank number))
        (setq value (mpm:name-spaces
                      (mpm:join (vl-remove-if-not 'mpm:nonblank (list number title revision)) (mpm:get 'title-sep config))
                      (mpm:get 'spaces config))
              value (strcat prefix value suffix))
        (setq value (strcat prefix base suffix "_" (mpm:pad index))))
      (setq value (mpm:safe-name value))
      (if (mpm:nonblank value) value (strcat "Sheet_" (mpm:pad index)))
    )

    (defun mpm:join-path (folder name)
      (strcat (vl-string-right-trim "/" folder) "/" name)
    )

    (defun mpm:temp-file (name folder extension / path separator)
      ;; AutoCAD 2026 can join the temporary directory with a backslash.
      (setq path (vl-filename-mktemp name folder extension)
            separator (vl-string-position 92 path nil T))
      (if separator (vl-string-subst "/" (chr 92) path separator) path)
    )

    (defun mpm:unique-path (folder base extension / path n)
      (setq path (mpm:join-path folder (strcat base extension)) n 1)
      (while (or (findfile path) (vl-file-directory-p path))
        (setq n (1+ n) path (mpm:join-path folder (strcat base "_" (mpm:pad n) extension))))
      path
    )

    (defun mpm:commit-file (staged target / rollback)
      (if (and (findfile target)
               (setq rollback (mpm:temp-file "mpm-old-" (vl-filename-directory target) ".pdf"))
               (not (vl-file-rename target rollback)))
        (setq rollback nil))
      (if (and (not (findfile target)) (vl-file-rename staged target))
        (progn (if rollback (vl-file-delete rollback)) target)
        (progn (if rollback (vl-file-rename rollback target)) nil))
    )

    (defun mpm:turn-off (layers / record name saved data)
      (foreach name layers
        (if (and (setq record (tblobjname "LAYER" name)) (setq data (entget record))
                 (> (mpm:get 62 data) 0)
                 (entmod (subst (cons 62 (- (mpm:get 62 data))) (assoc 62 data) data)))
          (setq saved (cons data saved))))
      saved
    )

    (defun mpm:restore-layers (saved / data)
      (foreach data saved (vl-catch-all-apply 'entmod (list data)))
    )

    (defun mpm:restore (saved / pair)
      (foreach pair saved (vl-catch-all-apply 'setvar (list (car pair) (cdr pair))))
    )

    (defun mpm:change-var (name value saved / previous status)
      (setq previous (getvar name))
      (if (and previous (not (equal previous value))
               (not (vl-catch-all-error-p (setq status (vl-catch-all-apply 'setvar (list name value))))))
        (cons (cons name previous) saved)
        saved)
    )

    (defun mpm:idle-p ()
      (= 0 (logand (getvar "CMDACTIVE") 3))
    )

    (defun mpm:plan-p ()
      (and (equal 0 (getvar "PERSPECTIVE"))
           (equal (trans '(1.0 0.0 0.0) 2 0 T) '(1.0 0.0 0.0) 1e-8)
           (equal (trans '(0.0 1.0 0.0) 2 0 T) '(0.0 1.0 0.0) 1e-8))
    )

    (defun mpm:paper-name (spec / paper name canonical start cross units first second)
      (setq paper (mpm:get 'paper spec) name (nth 3 paper)
            canonical (assoc (car paper) (mpm:paper-table)))
      ;; Select the medium in the same orientation as -PLOT. On Mac, asking
      ;; for a 90-degree plot rotation on the opposite medium can leave the
      ;; page and its plotted contents in incompatible coordinate systems.
      (if (and (equal paper canonical)
               (setq start (vl-string-search "(" name))
               (setq cross (vl-string-search " x " name start))
               (setq units (vl-string-search " " name (+ cross 3))))
        (progn
          (setq first (substr name (+ start 2) (- cross start 1))
                second (substr name (+ cross 4) (- units cross 3)))
          (if (/= (if (mpm:get 'wide spec) 1 0) (if (> (atof first) (atof second)) 1 0))
            (strcat (substr name 1 (1+ start)) second " x " first (substr name (1+ units)))
            name))
        name)
    )

    (defun mpm:plot-command (frame spec config path style / tab lower upper n scale origin mode common tail)
      (setq tab (mpm:get 'tab frame) mode (mpm:get 'shade config)
            lower (trans (car (mpm:points (mpm:get 'box frame))) 0 1)
            upper (trans (cadr (mpm:points (mpm:get 'box frame))) 0 1)
            n (mpm:get 'denominator spec)
            scale (if n (strcat "1=" (rtos (/ n (mpm:get 'unit spec)) 2 12)) "_Fit")
            origin (if (mpm:get 'center config) "_Center"
                     (strcat (rtos (mpm:get 'offset-x config) 2 8) "," (rtos (mpm:get 'offset-y config) 2 8)))
            common (list "_.-PLOT" "_Yes" "" (mpm:get 'device config) (mpm:paper-name spec)
                         "_Millimeters" (if (mpm:get 'wide spec) "_Landscape" "_Portrait")
                         (if (mpm:get 'upside-down config) "_Yes" "_No")
                         "_Window" "_non" lower "_non" upper scale origin "_Yes" style "_Yes")
            tail (if (= tab "Model")
                   (append (list mode) (if (member mode '("_VisualStyle" "_Render")) (list (mpm:get 'shade-name config))))
                   (list "_No" "_Yes" (if (= mode "_Hidden") "_Yes" "_No"))))
      (if (mpm:idle-p)
        (apply 'command-s (append common tail (list path "_No" "_Yes"))))
      (princ)
    )

    (defun mpm:pdf-ready-p (path / size stream header)
      (if (and (setq size (vl-file-size path)) (> size 8))
        (progn
          (if (setq stream (open path "r"))
            (progn (setq header (read-line stream)) (close stream)))
          (and header (mpm:prefix-p "%PDF-" header))))
    )

    (defun mpm:wait-pdf (path / tries)
      (setq tries 0)
      (while (and (not (mpm:pdf-ready-p path)) (< tries 8) (mpm:idle-p))
        (command-s "_.DELAY" 250)
        (setq tries (1+ tries)))
      (mpm:pdf-ready-p path)
    )

    (defun mpm:plot-one (frame spec config folder base style generated / path output copy n duplicate staged)
      (setq output (mpm:join-path folder (strcat base ".pdf"))
            output (if (and (mpm:get 'overwrite config) (not (member base generated))
                            (not (member output (mpm:get 'protected-paths config))))
                     output
                     (mpm:unique-path folder base ".pdf"))
            staged (findfile output)
            path (if staged (mpm:unique-path folder "MultiPlotMac-staging" ".pdf") output))
      (mpm:plot-command frame spec config path style)
      (if (and (mpm:wait-pdf path) (or (not staged) (mpm:commit-file path output)))
        (progn
          (setq copy 1 duplicate (list output))
          (repeat (1- (mpm:get 'copies config))
            (setq copy (1+ copy)
                  n (mpm:unique-path folder (strcat base "_C" (mpm:pad copy)) ".pdf"))
            (if (vl-file-copy output n) (setq duplicate (append duplicate (list n)))))
          duplicate)
        (progn
          (if (and staged (findfile path)) (prompt (strcat "\nPPP 임시 PDF 저장 위치 " path)))
          nil))
    )

    (defun mpm:render (frames config folder base / *error* saved hidden original-tab original-lts frame tab
                                                  spec selected filename paths new count index outcome lts generated geom-error)
      (defun *error* (message)
        (mpm:restore-layers hidden)
        (mpm:restore saved)
        (if original-tab (vl-catch-all-apply 'setvar (list "CTAB" original-tab)))
        (if original-lts (vl-catch-all-apply 'setvar (list "LTSCALE" original-lts)))
        (if message (prompt (strcat "\nPPP 출력 중단. " message)))
        (princ))
      (setq count 0 index 0 original-tab (getvar "CTAB") original-lts (getvar "LTSCALE"))
      (setq outcome
        (vl-catch-all-apply
          '(lambda ()
             (setq saved (mpm:change-var "FILEDIA" 0 saved)
                   saved (mpm:change-var "CMDECHO" 0 saved)
                   saved (mpm:change-var "BACKGROUNDPLOT" 0 saved)
                   saved (mpm:change-var "PLOTTRANSPARENCYOVERRIDE" (if (mpm:get 'transparent config) 2 0) saved)
                   hidden (mpm:turn-off (mpm:get 'off-layers config)))
             (while (and frames (mpm:idle-p) (not geom-error))
               (setq frame (car frames) frames (cdr frames) index (1+ index) tab (mpm:get 'tab frame)
                     spec (mpm:sheet-spec frame config) selected (mpm:plot-style config tab))
               (cond
                 ((not selected) (prompt (strcat "\nPPP 시트 " (mpm:pad index) " CTB/STB 형식 확인 필요.")))
                 ((not (mpm:get 'fits spec))
                  (prompt (strcat "\nPPP 시트 " (mpm:pad index) " 도곽이 지정 축척으로 용지에 들어가지 않습니다.")))
                 (T
                  (if (/= (getvar "CTAB") tab) (setvar "CTAB" tab))
                  (if (and (/= tab "Model") (> (getvar "CVPORT") 1)) (command-s "_.PSPACE"))
                  (if (and (= tab "Model") (not (mpm:plan-p)))
                    (prompt "\nPPP 모형 뷰에서 PLAN → World를 설정한 후 출력하세요.")
                    (progn
                      (if (and (mpm:get 'auto-lts config) (= tab "Model"))
                        (progn
                          (setq lts (* (cond ((mpm:get 'denominator spec)) ((mpm:get 'auto spec)))
                                        (mpm:get 'lts-factor config)))
                          (if (not (equal lts (getvar "LTSCALE") 1e-8)) (setvar "LTSCALE" lts))))
                      (setq filename (mpm:filename frame config base index))
                      (prompt (strcat "\nPPP " (mpm:pad index) " " filename (if (mpm:get 'wide spec) " · 가로" " · 세로") " 출력 중"))
                      (setq new (vl-catch-all-apply 'mpm:plot-one (list frame spec config folder filename selected generated)))
                      (if (and new (not (vl-catch-all-error-p new)))
                        (setq paths (append paths new) count (1+ count) generated (cons filename generated))
                        (progn
                          (prompt "\nPPP PDF 생성이 확인되지 않아 이 DWG의 출력을 중단합니다. 장치·용지·CTB를 확인하세요.")
                          (if (vl-catch-all-error-p new) (prompt (strcat "\n" (vl-catch-all-error-message new))))
                          (setq geom-error T)))
                      (if (and (> (mpm:get 'delay config) 0.0) frames (mpm:idle-p))
                        (command-s "_.DELAY" (min 32767 (fix (* 1000.0 (mpm:get 'delay config)))))))))))
           ) nil))
      (mpm:restore-layers hidden)
      (mpm:restore saved)
      (if (/= (getvar "CTAB") original-tab) (setvar "CTAB" original-tab))
      (if (/= (getvar "LTSCALE") original-lts) (setvar "LTSCALE" original-lts))
      (if (vl-catch-all-error-p outcome) (prompt (strcat "\nPPP " (vl-catch-all-error-message outcome))))
      (prompt (strcat "\nPPP " (itoa count) "개 도곽 출력. 저장 폴더 " folder))
      paths
    )

    (defun mpm:relative-tabs (target / tabs)
      (setq tabs (layoutlist))
      (cond ((= target "Model") (list "Model"))
            ((= target "Both") (cons "Model" tabs))
            ((= target "Create") (list "Model"))
            (T tabs))
    )

    (defun mpm:base-for (config / source)
      (setq source (mpm:get 'base config))
      (if (mpm:nonblank source) source (vl-filename-base (getvar "DWGNAME")))
    )

    (defun mpm:output-folder (config parent base / target)
      (if (mpm:get 'per-dwg config)
        (progn
          (setq target (mpm:join-path parent (mpm:safe-name base)))
          (if (or (vl-file-directory-p target) (vl-mkdir target)) target))
        parent)
    )

    (defun mpm:same-path (a b)
      (and a b
        (equal (if (= "/private/tmp/" (substr a 1 13)) (substr a 9) a)
               (if (= "/private/tmp/" (substr b 1 13)) (substr b 9) b)))
    )

    (defun mpm:current-path ()
      (if (= 1 (getvar "DWGTITLED")) (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
    )

    (defun mpm:pick-insert (/ selection picked entity data)
      (setq picked (ssget "_I" '((0 . "INSERT"))))
      (setq entity
        (if (and picked (= 1 (sslength picked))) (ssname picked 0)
          (if (setq selection (entsel "\n대표 도곽 블록 한 개를 선택하세요: ")) (car selection))))
      (if entity
        (progn
          (setq data (entget entity))
          (if (= "INSERT" (mpm:get 0 data)) entity (alert "도곽의 블록 참조를 선택하세요."))))
    )

    (defun mpm:window (/ a b box)
      (if (and (setq a (getpoint "\n출력 범위 첫 모서리 <Enter 완료>: "))
               (setq b (getcorner a "\n맞은편 모서리: "))
               (setq box (mpm:box (mapcar '(lambda (p) (trans p 1 0)) (list a b)))))
        (if (mpm:valid-box-p box) box
          (progn (prompt "\n범위의 폭과 높이가 필요합니다.") nil)))
    )

    (defun mpm:window-frames (/ box frames tab)
      (setq tab (getvar "CTAB"))
      (while (setq box (mpm:window))
        (if (not (vl-some '(lambda (frame) (equal box (mpm:get 'box frame) 1e-7)) frames))
          (setq frames (cons (mpm:frame box tab nil) frames))))
      (reverse frames)
    )

    (defun mpm:register (names / entity data name transform box extra mpm:geometry-cache)
      (if (setq entity (mpm:pick-insert))
        (progn
          (setq data (entget entity) name (mpm:effective-name data) transform (mpm:insert-transform data))
          (if (and name transform)
            (progn
              (if (not (mpm:block-window data))
                (progn
                  (prompt "\n이 블록의 바깥 사각 경계를 지정하면 같은 이름의 삽입본에도 적용됩니다.")
                  (if (setq box (mpm:window))
                    (setq extra (mapcar '(lambda (p) (mpm:to-local p transform)) (mpm:corners box))))))
              (if (or extra (mpm:block-window data))
                (progn
                  (prompt (strcat "\nPPP 등록 " name ". 같은 이름의 삽입본을 검색합니다."))
                  (mpm:put (strcase name) (list (cons 'name name) (cons 'points extra)) names))
                names))
            (progn (alert "평면에서 삽입된 일반 도곽 블록을 선택하세요.") names)))
        names)
    )

    (defun mpm:registered-window (data names / points xf)
      (if (and (setq points (mpm:get 'points (mpm:get (strcase (mpm:effective-name data)) names)))
               (setq xf (mpm:insert-transform data)))
        (mpm:box (mapcar '(lambda (p) (mpm:to-world p xf)) points))
        (mpm:block-window data))
    )

    (defun mpm:register-meta (/ entity data xf name attrs method key answer attr names mappings box)
      (if (and (setq entity (mpm:pick-insert))
               (setq data (entget entity)) (setq name (mpm:effective-name data))
               (setq xf (mpm:insert-transform data)))
        (progn
          (setq attrs (mpm:attr-values entity))
          (if attrs
            (progn
              (initget "Attribute Window")
              (setq method (cond ((getkword "\n추출 방식 [Attribute=속성 태그/Window=문자 영역] <Attribute>: ")) ("Attribute"))))
            (setq method "Window"))
          (if (= method "Attribute")
            (progn
              (setq names (mapcar 'car attrs))
              (prompt (strcat "\n이 블록의 속성 태그 " (mpm:join names ", ")))
              (foreach key '("도면명" "도면번호" "축척" "수정번호")
                (setq answer (strcase (mpm:trim (getstring T (strcat "\n" key " 태그 <Enter 건너뜀>: ")))))
                (while (and (/= answer "") (not (member answer names)))
                  (setq answer (strcase (mpm:trim (getstring T (strcat "\n" key " 태그를 목록에서 정확히 입력하세요 <Enter 건너뜀>: "))))))
                (setq mappings (cons (if (/= answer "") answer) mappings))))
            (foreach key '("도면명" "도면번호" "축척" "수정번호")
              (prompt (strcat "\n" key " 문자 영역을 두 점으로 지정합니다."))
              (if (setq box (mpm:window))
                (setq box (mpm:box (mapcar '(lambda (p) (mpm:to-local p xf)) (mpm:corners box)))))
              (setq mappings (cons box mappings))))
          (if (vl-some '(lambda (field) field) mappings)
            (cons (strcase name)
              (list (cons 'name name) (cons 'kind (if (= method "Attribute") "Attr" "Zone"))
                    (cons 'fields (reverse mappings))
                    (cons 'entity entity))))))
    )

    (defun mpm:pick-frames (config names / tab selected i entity data box result mpm:geometry-cache)
      (setq tab (getvar "CTAB"))
      (prompt "\n출력할 도곽 블록 또는 닫힌 사각 폴리선을 선택하세요: ")
      (setq selected (ssget (list '(0 . "INSERT,LWPOLYLINE,POLYLINE")
                                  (cons 410 (mpm:escape-pattern tab)))))
      (if selected
        (progn
          (setq i 0.0)
          (repeat (sslength selected)
            (setq entity (ssname selected i) i (1+ i) data (entget entity))
            (if (and (or (not (mpm:get 'omit-hidden config)) (mpm:visible-p data))
                     (setq box (if (= "INSERT" (mpm:get 0 data)) (mpm:registered-window data names)
                                  (mpm:entity-box entity data))))
              (setq result (cons (mpm:frame box tab entity) result))))))
      (reverse result)
    )

    (defun mpm:current-frames (config names templates picked overrides / source scope frames)
      (setq source (mpm:get 'source config) scope (mpm:get 'scope config))
      (if (or (member source '("Picked" "Window")) (/= scope "All"))
        (setq frames (vl-remove-if-not '(lambda (frame) (member (mpm:get 'tab frame) (mpm:get 'tabs config))) picked))
        (setq frames (mpm:all-frames config names)))
      (setq frames (mpm:sorted-frames (mpm:map-meta frames templates config) config))
      (mapcar
        '(lambda (frame) (mpm:put 'override (mpm:get (mpm:frame-id frame) overrides) frame))
        frames)
    )

    (defun mpm:frame-id (frame)
      (list (mpm:get 'tab frame) (mpm:get 'handle frame) (mpm:get 'box frame))
    )

    (defun mpm:frame-label (frame index config / meta box spec)
      (setq meta (mpm:get 'meta frame) box (mpm:get 'box frame) spec (mpm:sheet-spec frame config))
      (strcat (mpm:pad index) "   [" (mpm:get 'tab frame) "]   "
              (mpm:join (vl-remove-if-not 'mpm:nonblank (list (mpm:get 'number meta) (mpm:get 'title meta)
                                                             (mpm:get 'name frame))) "  ")
              "   " (rtos (mpm:width box) 2 0) " × " (rtos (mpm:height box) 2 0)
              "   " (car (mpm:get 'paper spec)) " · " (if (mpm:get 'wide spec) "가로" "세로"))
    )

    (defun mpm:frame-labels (frames config / index)
      (setq index 0)
      (mapcar '(lambda (frame) (setq index (1+ index)) (mpm:frame-label frame index config)) frames)
    )



    (defun mpm:box-layer ()
      (or (tblsearch "LAYER" "PLOT_BOX")
          (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
                     (2 . "PLOT_BOX") (70 . 0) (62 . 221) (6 . "Continuous") (290 . 0))))
    )

    (defun mpm:draw-boxes (frames / frame points count)
      (setq count 0)
      (if (and frames (mpm:box-layer))
        (foreach frame frames
          (setq points (mpm:corners (mpm:get 'box frame)))
          (if (entmake
                (append '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (8 . "PLOT_BOX")
                          (100 . "AcDbPolyline") (90 . 4) (70 . 1))
                  (mapcar '(lambda (p) (list 10 (car p) (cadr p))) points)))
            (setq count (1+ count)))))
      (prompt (strcat "\nPPP Plot_Box " (itoa count) "개 생성."))
      (princ)
    )

    (defun mpm:boxes-like (/ choice entity data layer current selection i box bounds)
      (if (and (setq choice (entsel "\n도곽 사각 폴리선 하나를 선택하세요: "))
               (setq entity (car choice)) (setq data (entget entity))
               (member (mpm:get 0 data) '("LWPOLYLINE" "POLYLINE"))
               (mpm:entity-box entity data)
               (setq layer (mpm:get 8 data) current (getvar "CTAB"))
               (setq selection (ssget "_X" (list '(0 . "LWPOLYLINE,POLYLINE") (cons 8 (mpm:escape-pattern layer))
                                               (cons 410 (mpm:escape-pattern current))))))
        (progn
          (setq i 0.0)
          (repeat (sslength selection)
            (setq entity (ssname selection i) i (1+ i))
            (if (and (setq box (mpm:entity-box entity (entget entity))) (not (member box bounds)))
              (setq bounds (cons box bounds))))
          (mapcar '(lambda (box) (mpm:frame box current nil)) (mpm:outer-boxes bounds))))
    )

    (defun mpm:add-plot-boxes (frames / existing)
      (setq existing (mpm:source-frames "Box" nil (list (getvar "CTAB")) nil))
      (mpm:draw-boxes
        (vl-remove-if
          '(lambda (frame)
             (vl-some '(lambda (box) (equal (mpm:get 'box frame) (mpm:get 'box box) 1e-6)) existing))
          frames))
    )

    (defun mpm:delete-plot-boxes (/ frames answer count)
      (setq frames (mpm:source-frames "Box" nil (list (getvar "CTAB")) nil))
      (if frames
        (progn
          (initget "Yes No")
          (setq answer (getkword (strcat "\n현재 공간의 Plot_Box 사각 도곽 " (itoa (length frames))
                                       "개 삭제 [Yes/No] <No>: ")) count 0)
          (if (= "Yes" answer)
            (progn
              (foreach frame frames
                (if (entdel (mpm:get 'entity frame)) (setq count (1+ count))))
              (prompt (strcat "\nPPP Plot_Box " (itoa count) "개 삭제."))))))
      (princ)
    )

    (defun mpm:off-layer-pick (/ selection i name names)
      (prompt "\n출력할 때 끌 레이어의 객체를 선택하세요: ")
      (if (setq selection (ssget))
        (progn
          (setq i 0.0)
          (repeat (sslength selection)
            (setq name (mpm:get 8 (entget (ssname selection i))) i (1+ i))
            (if (and name (not (member name names))) (setq names (cons name names))))
          (mpm:join (reverse names) ", ")))
    )

    (defun mpm:layout-name (base number / attempt suffix)
      (setq attempt (strcat base "_" (mpm:pad number)) suffix 1)
      (while (member (strcase attempt) (mapcar 'strcase (layoutlist)))
        (setq suffix (1+ suffix) attempt (strcat base "_" (mpm:pad number) "_" (itoa suffix))))
      attempt
    )

    (defun mpm:make-layouts (frames config / *error* initial saved group result frame box name i spec width height scale c viewport)
      (defun *error* (msg)
        (if (and (mpm:idle-p) group) (command-s "_.UNDO" "_End"))
        (mpm:restore saved)
        (vl-catch-all-apply 'setvar (list "CTAB" initial))
        (if msg (prompt (strcat "\nPPP 배치 생성 중단. " msg)))
        (princ))
      (setq initial (getvar "CTAB") i 0
            saved (mpm:change-var "LAYOUTCREATEVIEWPORT" 0 saved))
      (if (mpm:idle-p)
        (progn
          (command-s "_.UNDO" "_Begin")
          (setq group T)
          (foreach frame frames
            (if (and (mpm:idle-p) (= "Model" (mpm:get 'tab frame))
                     (setq spec (mpm:sheet-spec frame config)) (mpm:get 'fits spec))
              (progn
                (setq i (1+ i) box (mpm:get 'box frame) name (mpm:layout-name "PPP" i)
                      scale (/ (cond ((mpm:get 'denominator spec)) ((mpm:get 'auto spec))) (mpm:get 'unit spec))
                      width (/ (mpm:width box) scale) height (/ (mpm:height box) scale)
                      c (list (* 0.5 (+ (car box) (caddr box))) (* 0.5 (+ (cadr box) (cadddr box))) 0.0))
                (command-s "_.-LAYOUT" "_New" name)
                (if (member name (layoutlist))
                  (progn
                    (setvar "CTAB" name)
                    (command-s "_.MVIEW" "_non" '(0.0 0.0 0.0) "_non" (list width height 0.0))
                    (setq viewport (entlast))
                    (if (and viewport (= "VIEWPORT" (mpm:get 0 (entget viewport))))
                      (progn
                        (command-s "_.MSPACE")
                        (command-s "_.ZOOM" "_Center" "_non" (trans c 0 1) (mpm:height box))
                        (command-s "_.PSPACE")
                        (command-s "_.MVIEW" "_Lock" "_On" viewport "")
                        (setq result (cons name result)))))))))
          (if (mpm:idle-p) (command-s "_.UNDO" "_End"))
          (setq group nil)))
      (mpm:restore saved)
      (if (/= initial (getvar "CTAB")) (setvar "CTAB" initial))
      (prompt (strcat "\nPPP 배치 " (itoa (length result)) "개 생성."))
      (reverse result)
    )

    (defun mpm:write-lines (file lines / stream line)
      (if (setq stream (open file "w" "utf8"))
        (progn
          (foreach line lines (write-line line stream))
          (close stream)
          file))
    )

    (defun mpm:read-lines (file / stream line lines)
      (if (setq stream (open file "r" "utf8"))
        (progn
          (while (setq line (read-line stream)) (setq lines (cons line lines)))
          (close stream)))
      (reverse lines)
    )

    (defun mpm:with-tabs (config / target)
      (setq target (mpm:get 'target config))
      (mpm:put 'tabs
        (if (mpm:get 'inside-layout config)
          (if (/= "Model" (getvar "CTAB")) (list (getvar "CTAB")))
          (mpm:relative-tabs target))
        (mpm:put 'model-mm (mpm:mm-per-unit (mpm:get 'unit-code config)) config))
    )

    (defun mpm:get-frames (config names templates)
      (mpm:sorted-frames (mpm:map-meta (mpm:all-frames config names) templates config) config)
    )

    (defun mpm:queue-file (index / job expected current config frames path files)
      (if (setq job (vl-bb-ref 'mpm-job))
        (progn
          (setq expected (nth (1- index) (mpm:get 'files job))
                current (mpm:current-path))
          (prompt (strcat "\nPPP DWG " (itoa index) "/" (itoa (length (mpm:get 'files job))) " " expected))
          (if (mpm:same-path expected current)
            (progn
              (setq config (mpm:with-tabs (mpm:get 'config job))
                    config (mpm:put 'protected-paths (mpm:get 'results job) config)
                    frames (mpm:get-frames config (mpm:get 'names job) (mpm:get 'templates job))
                    path (mpm:output-folder config (mpm:get 'folder job) (vl-filename-base expected)))
              (if (and frames path)
                (setq files (mpm:render frames config path (vl-filename-base expected)))
                (prompt "\nPPP 출력할 도곽 또는 접근 가능한 저장 폴더를 찾지 못했습니다.")))
            (prompt "\nPPP 현재 DWG 경로를 확인할 수 없어 이 파일을 건너뜁니다."))
          (if files (setq job (mpm:put 'results (append (mpm:get 'results job) files) job)))
          (vl-bb-set 'mpm-job job)))
      (princ)
    )

    (defun mpm:finish-queue (/ job)
      (if (setq job (vl-bb-ref 'mpm-job))
        (progn
          (vl-file-delete (mpm:get 'script job))
          (vl-bb-set 'mpm-job nil)
          (vl-bb-set 'mpm-worker nil)
          (prompt (strcat "\nPPP 목록 처리 완료. PDF " (itoa (length (mpm:get 'results job))) "개. "
                          (mpm:get 'folder job)))))
      (princ)
    )

    (defun mpm:launch-queue (files names templates config folder / script previous index file lines stale)
      (setq script (mpm:temp-file "mpm-queue-" nil ".scr") previous (mpm:current-path) index 0)
      (foreach file files
        (setq index (1+ index))
        (if (not (mpm:same-path file previous))
          ;; A locked drawing may ask for the default read-only opening. The first
          ;; expression can be consumed by that prompt without losing the worker call.
          (setq lines (append lines (list "_.OPEN" (strcat (chr 34) file (chr 34)) "(princ)"))))
        (setq lines (append lines
          (list (strcat "(progn (if (vl-bb-ref 'mpm-job) (progn (eval (vl-bb-ref 'mpm-worker)) (mpm:queue-file "
                        (itoa index) "))) (princ))")))
              previous file))
      (setq lines (append lines (list "(progn (if (vl-bb-ref 'mpm-job) (progn (eval (vl-bb-ref 'mpm-worker)) (mpm:finish-queue))) (princ))" "")))
      (if (and (= 0 (logand (getvar "CMDACTIVE") 15)) (mpm:write-lines script lines))
        (progn
          (if (setq stale (mpm:get 'script (vl-bb-ref 'mpm-job))) (vl-file-delete stale))
          (vl-bb-set 'mpm-worker mpm:worker-code)
          (vl-bb-set 'mpm-job
            (list (cons 'files files) (cons 'names names) (cons 'templates templates)
                  (cons 'config config) (cons 'folder folder) (cons 'script script) '(results)))
          (prompt (strcat "\nPPP DWG " (itoa (length files)) "개 순차 출력. " folder))
          (command "_.SCRIPT" script))
        (alert "목록 출력을 시작할 수 없습니다. CAD 명령과 저장 폴더를 확인하세요."))
      (princ)
    )
  )
)
(eval mpm:worker-code)

(setq mpm:dcl
  '(
    "mpm_sheet_fields : column {"
    "  : popup_list { key = \"paper\"; label = \"용지\"; edit_width = 33; }"
    "  : popup_list { key = \"direction\"; label = \"방향\"; edit_width = 30; list = \"자동 회전\\n가로\\n세로\"; value = \"0\"; }"
    "  : popup_list { key = \"scale_mode\"; label = \"축척\"; edit_width = 30; list = \"도곽 기준 자동\\n용지에 맞춤 (Fit)\\n고정 축척\"; value = \"1\"; }"
    "  : edit_box { key = \"denominator\"; label = \"고정 축척 1 :\"; value = \"100\"; edit_width = 7; fixed_width = true; }"
    "}"
    ""
    "mpm_fold_icon : button { key = \"files_fold\"; label = \"▸\"; width = 3.4; fixed_width = true; }"
    "mpm_file_area : boxed_column {"
    "  label = \"출력 도면 목록\";"
    "  alignment = top;"
    "  : row {"
    "    : text { key = \"files_caption\"; width = 10; fixed_width = true; }"
    "  }"
    "  : row {"
    "    alignment = top;"
    "    : list_box { key = \"files\"; width = 24; height = 20; multiple_select = true; fixed_width = true; }"
    "    : column {"
    "      width = 12;"
    "      alignment = top;"
    "      : button { key = \"folder_add\"; label = \"폴더 선택…\"; }"
    "      : toggle { key = \"recurse\"; label = \"하위 폴더\"; }"
    "      : button { key = \"file_add\"; label = \"파일 선택…\"; }"
    "      : button { key = \"opened\"; label = \"열린 파일…\"; }"
    "      : spacer { height = 0.4; }"
    "      : button { key = \"first\"; label = \"맨 위\"; }"
    "      : button { key = \"up\"; label = \"위\"; }"
    "      : button { key = \"down\"; label = \"아래\"; }"
    "      : button { key = \"last\"; label = \"맨 아래\"; }"
    "      : spacer { height = 0.4; }"
    "      : button { key = \"file_del\"; label = \"선택 삭제\"; }"
    "      : button { key = \"clear\"; label = \"모두 삭제\"; }"
    "      : button { key = \"az\"; label = \"이름순\"; }"
    "      : button { key = \"file_reverse\"; label = \"전체 역순\"; }"
    "      : spacer { height = 0.4; }"
    "      : button { key = \"list_save\"; label = \"목록 저장…\"; }"
    "      : button { key = \"list_load\"; label = \"새 목록…\"; }"
    "      : button { key = \"list_append\"; label = \"목록 추가…\"; }"
    "    }"
    "  }"
    "  : row {"
    "    : text { key = \"file_info\"; width = 23; fixed_width = true; }"
    "    : button { key = \"open_one\"; label = \"열기\"; width = 9; fixed_width = true; }"
    "  }"
    "}"
    "mpm_center : column {"
    "  fixed_height = true;"
    "  width = 35.5;"
    "  alignment = top;"
    "  : boxed_column {"
    "    label = \"도곽 형태\";"
    "    : popup_list { key = \"source\"; edit_width = 29; list = \"지정 레이어 (Plot_Box)\\n등록한 이름의 블록 모두\\n이번에 선택한 블록\\n두 점씩 지정\\n최대 영역\"; value = \"1\"; }"
    "    : list_box { key = \"blocks\"; label = \"등록 블록\"; width = 31; height = 3; fixed_width = true; }"
    "    : row {"
    "      : button { key = \"register\"; label = \"대표 블록 등록\"; }"
    "      : button { key = \"reg_del\"; label = \"삭제\"; width = 8; fixed_width = true; }"
    "    }"
    "  }"
    "  : boxed_column {"
    "    label = \"도면명 추출\";"
    "    : list_box { key = \"title_blocks\"; width = 31; height = 2; fixed_width = true; is_tab_stop = false; }"
    "    : row {"
    "      : toggle { key = \"extract\"; label = \"도면명 추출\"; }"
    "      : button { key = \"title_config\"; label = \"등록 · 편집…\"; }"
    "    }"
    "  }"
    "  : boxed_row {"
    "    label = \"Plot_Box\";"
    "    : button { key = \"box_draw\"; label = \"그리기\"; }"
    "    : button { key = \"box_make\"; label = \"생성\"; }"
    "    : button { key = \"box_del\"; label = \"삭제\"; }"
    "  }"
    "  : boxed_column {"
    "    label = \"출력 대상 및 범위\";"
    "    : popup_list { key = \"target\"; label = \"대상\"; edit_width = 22; list = \"모형\\n배치\\n모형 + 배치\\n배치 생성\"; value = \"0\"; }"
    "    : popup_list { key = \"scope\"; label = \"범위\"; edit_width = 22; list = \"전체 도곽\\n선택한 도곽\\n현재 배치의 선택 도곽\"; value = \"0\"; }"
    "    : toggle { key = \"omit_hidden\"; label = \"숨긴 도곽 제외\"; value = \"1\"; }"
    "    : row {"
    "      : button { key = \"pick\"; label = \"도곽 선택…\"; }"
    "      : button { key = \"review\"; label = \"도면에서 순서 보기…\"; }"
    "    }"
    "    : button { key = \"sheet_options\"; label = \"도곽별 용지 · 축척…\"; }"
    "  }"
    "}"
    "mpm_order_select : popup_list { key = \"order\"; value = \"0\";"
    "  edit_width = 34;"
    "  list = \"행 우선\\n행 지그재그\\n열 우선\\n열 지그재그 (각 열 위에서 아래)\\n도면번호순\\n선택순\";"
    "}"
    "mpm_right : column {"
    "  fixed_height = true;"
    "  width = 45;"
    "  alignment = top;"
    "  : boxed_column {"
    "    label = \"플롯 설정\";"
    "    : popup_list { key = \"device\"; label = \"기기\"; edit_width = 35; }"
    "    : row {"
    "      : edit_box { key = \"style\"; label = \"CTB / STB\"; edit_width = 18; }"
    "      : button { key = \"style_pick\"; label = \"선택…\"; width = 9; fixed_width = true; }"
    "    }"
    "    : row {"
    "      : toggle { key = \"iso\"; label = \"ISO 용지만\"; value = \"1\"; }"
    "      : button { key = \"advanced\"; label = \"플롯 상세…\"; }"
    "    }"
    "  }"
    "  : boxed_column {"
    "    label = \"용지 및 축척\";"
    "    mpm_sheet_fields;"
    "    : popup_list { key = \"unit_code\"; label = \"모형 단위\"; edit_width = 26; list = \"자동 (INSUNITS)\\nmm\\nm\\ncm\\nin\"; value = \"0\"; }"
    "  }"
    "  : boxed_column {"
    "    label = \"정렬 및 순서\";"
    "    mpm_order_select;"
    "    : row {"
    "      : toggle { key = \"confirm_order\"; label = \"도면에서 순서 확인\"; }"
    "      : button { key = \"sort\"; label = \"정렬 설정…\"; }"
    "    }"
    "  }"
    "  : boxed_column {"
    "    label = \"PDF 저장\";"
    "    : text { key = \"save_info\"; width = 34; fixed_width = true; }"
    "    : button { key = \"output\"; label = \"파일명 · 저장…\"; }"
    "  }"
    "}"
    "mpm_plot_footer : column {"
    "  : spacer { height = 0.3; }"
    "  : text { key = \"status\"; width = 65; fixed_width = true; }"
    "  : row {"
    "    : popup_list { key = \"plot_source\"; edit_width = 17; list = \"현재 도면\\nDWG 목록\"; value = \"0\"; }"
    "    spacer;"
    "    : button { key = \"help\"; label = \"도움말\"; fixed_width = true; width = 10; }"
    "    : button { key = \"recenter\"; label = \"창 중앙정렬\"; fixed_width = true; width = 13; }"
    "    : button { key = \"cancel\"; label = \"닫기\"; is_cancel = true; fixed_width = true; width = 8; }"
    "    : button { key = \"plot\"; label = \"플롯\"; is_default = true; fixed_width = true; width = 10; }"
    "  }"
    "}"
    ""
    "mpm_main : dialog {"
    "  label = \"MultiPlot(다중플롯) for Mac\";"
    "  : column {"
    "    : row {"
    "      alignment = top;"
    "      : column {"
    "        width = 40;"
    "        alignment = top;"
    "        mpm_file_area;"
    "      }"
    "      : mpm_fold_icon { label = \"◂\"; }"
    "      mpm_center;"
    "      : spacer { width = 1; }"
    "      mpm_right;"
    "    }"
    "    mpm_plot_footer;"
    "    : spacer { height = 1.8; }"
    "  }"
    "}"
    "mpm_main_folded : dialog {"
    "  label = \"MultiPlot(다중플롯) for Mac\";"
    "  : column {"
    "    : row {"
    "      alignment = top;"
    "      mpm_fold_icon;"
    "      mpm_center;"
    "      : spacer { width = 1; }"
    "      mpm_right;"
    "    }"
    "    mpm_plot_footer;"
    "    : spacer { height = 1.8; }"
    "  }"
    "}"
    ""
    "mpm_advanced : dialog {"
    "label = \"플롯 상세\";"
    ": boxed_column {"
    "label = \"스타일과 출력 장치\";"
    ": row {"
    ": toggle { key = \"apply_layout\"; label = \"CTB / STB를 배치에도 적용\"; }"
    ": toggle { key = \"original_style\"; label = \"각 DWG 원래 스타일 사용\"; }"
    "}"
    ": row {"
    ": toggle { key = \"transparent\"; label = \"투명도 출력\"; }"
    ": edit_box { key = \"copies\"; label = \"부수\"; edit_width = 6; }"
    "}"
    ": popup_list { key = \"shade\"; label = \"음영\"; list = \"표시되는 대로\\n기존 와이어프레임\\n기존 숨김\\n비주얼 스타일\\n렌더 프리셋\"; value = \"1\"; }"
    ": edit_box { key = \"shade_name\"; label = \"비주얼 스타일 / 렌더 이름\"; edit_width = 16; }"
    ": edit_box { key = \"off_layers\"; label = \"출력에서 끌 레이어 (쉼표 구분)\"; edit_width = 29; }"
    ": button { key = \"off_pick\"; label = \"객체로 레이어 선택\"; }"
    "}"
    ": boxed_column {"
    "label = \"축척과 배치\";"
    ": row {"
    ": toggle { key = \"auto_lts\"; label = \"도곽별 자동 선축척\"; }"
    ": edit_box { key = \"lts_factor\"; label = \"×\"; edit_width = 7; }"
    ": edit_box { key = \"adjust\"; label = \"자동 축척 조정 배율\"; edit_width = 7; }"
    "}"
    ": row {"
    ": toggle { key = \"upside_down\"; label = \"뒤집기\"; }"
    ": toggle { key = \"center\"; label = \"용지 중앙\"; }"
    ": edit_box { key = \"offset_x\"; label = \"X (mm)\"; edit_width = 7; }"
    ": edit_box { key = \"offset_y\"; label = \"Y (mm)\"; edit_width = 7; }"
    "}"
    ": edit_box { key = \"custom_media\"; label = \"사용자 용지 (PC3 표시 이름)\"; edit_width = 30; }"
    ": row {"
    ": edit_box { key = \"media_w\"; label = \"폭 (mm)\"; edit_width = 8; }"
    ": edit_box { key = \"media_h\"; label = \"높이 (mm)\"; edit_width = 8; }"
    "}"
    "}"
    "ok_cancel;"
    "}"
    "mpm_sort : dialog {"
    "label = \"정렬 및 순서\";"
    ": popup_list { key = \"corner\"; label = \"기준 모서리\"; list = \"왼쪽 위\\n오른쪽 위\\n왼쪽 아래\\n오른쪽 아래\"; value = \"0\"; }"
    "mpm_order_select;"
    ": row {"
    ": edit_box { key = \"sort_tol\"; label = \"정렬 오차 (mm)\"; edit_width = 8; }"
    ": toggle { key = \"reverse\"; label = \"역순\"; }"
    ": toggle { key = \"confirm_order\"; label = \"출력 전 순서 확인\"; }"
    "}"
    "ok_cancel;"
    "}"
    "mpm_output : dialog {"
    "label = \"파일명 및 저장 폴더\";"
    ": row {"
    ": edit_box { key = \"prefix\"; label = \"접두어\"; edit_width = 10; }"
    ": edit_box { key = \"base\"; label = \"도면명 (빈칸은 DWG 이름)\"; edit_width = 18; }"
    ": edit_box { key = \"suffix\"; label = \"접미어\"; edit_width = 10; }"
    "}"
    ": edit_box { key = \"output_dir\"; label = \"PDF 저장 폴더\"; edit_width = 52; }"
    ": row {"
    ": button { key = \"destination\"; label = \"폴더 선택…\"; }"
    ": toggle { key = \"lock_folder\"; label = \"폴더 고정\"; }"
    ": toggle { key = \"per_dwg\"; label = \"DWG별 하위 폴더\"; }"
    "}"
    ": row {"
    ": toggle { key = \"overwrite\"; label = \"같은 이름 PDF 덮어쓰기\"; }"
    "}"
    ": edit_box { key = \"delay\"; label = \"장마다 지연 (초)\"; edit_width = 8; }"
    "ok_cancel;"
    "}"
    "mpm_titles : dialog {"
    "label = \"도면명 · 번호 추출\";"
    ": list_box { key = \"title_names\"; label = \"등록된 블록\"; width = 36; height = 7; }"
    ": row {"
    ": button { key = \"title_add\"; label = \"대표 블록에서 등록\"; }"
    ": button { key = \"title_del\"; label = \"선택 삭제\"; }"
    "}"
    ": edit_box { key = \"text_tol\"; label = \"같은 줄 문자 오차 (블록 단위)\"; edit_width = 8; }"
    ": row {"
    ": edit_box { key = \"row_sep\"; label = \"줄 사이\"; edit_width = 6; }"
    ": edit_box { key = \"title_sep\"; label = \"번호–도면명 사이\"; edit_width = 6; }"
    ": popup_list { key = \"spaces\"; label = \"빈칸\"; list = \"유지\\n제거\\n밑줄 (_)\\n하이픈 (-)\"; value = \"0\"; }"
    "}"
    "ok_cancel;"
    "}"
    "mpm_sheet : dialog {"
    "label = \"선택 도곽의 용지 · 축척\";"
    ": text { key = \"sheet_info\"; width = 35; }"
    "mpm_sheet_fields;"
    ": row {"
    ": button { key = \"accept\"; label = \"적용\"; is_default = true; }"
    ": button { key = \"reset\"; label = \"공통 설정 사용\"; }"
    ": button { key = \"cancel\"; label = \"취소\"; is_cancel = true; }"
    "}"
    "}"
    "mpm_list : dialog {"
    "label = \"MultiPlot(다중플롯) for Mac\";"
    ": text { key = \"list_label\"; width = 64; }"
    ": list_box { key = \"rows\"; width = 70; height = 14; multiple_select = true; }"
    ": row {"
    ": button { key = \"accept\"; label = \"적용\"; is_default = true; }"
    ": button { key = \"inspect\"; label = \"도면에서 보기\"; }"
    ": button { key = \"cancel\"; label = \"닫기\"; is_cancel = true; }"
    "}"
    "}"
    "mpm_style : dialog {"
    "label = \"플롯 스타일 선택\";"
    ": text { key = \"style_label\"; width = 36; }"
    ": list_box { key = \"styles\"; width = 40; height = 10; }"
    ": row {"
    ": button { key = \"accept\"; label = \"선택 적용\"; is_default = true; }"
    ": button { key = \"current_style\"; label = \"도면 설정\"; }"
    ": button { key = \"no_style\"; label = \"도면 색상\"; }"
    ": button { key = \"cancel\"; label = \"취소\"; is_cancel = true; }"
    "}"
    "}"
    "mpm_folder : dialog {"
    "label = \"폴더 선택\";"
    ": edit_box { key = \"path\"; label = \"폴더 경로\"; edit_width = 64; }"
    ": button { key = \"browse\"; label = \"이 폴더에 있는 파일로 지정…\"; }"
    "ok_cancel;"
    "}"
  )
)

(defun mpm:absolute (value / path home)
  (setq path (mpm:trim value) home (getenv "HOME"))
  (if (and home (mpm:prefix-p "~/" path)) (setq path (strcat home (substr path 2))))
  (if (and (mpm:prefix-p "/" path)
           (not (vl-string-search (chr 10) path)) (not (vl-string-search (chr 13) path))
           (not (vl-string-search (chr 34) path)))
    path)
)

(defun mpm:default-dir (/ home folder)
  (setq home (getenv "HOME")
        folder (if home (strcat home "/Downloads")))
  (cond ((and folder (vl-file-directory-p folder)) folder)
        ((mpm:nonblank (getvar "DWGPREFIX")) (getvar "DWGPREFIX"))
        (T (getvar "TEMPPREFIX")))
)

(defun mpm:defaults ()
  (list
    '("paper" . "A3") '("direction" . "0") '("scale_mode" . "1") '("denominator" . "100")
    '("device" . "AutoCAD PDF (General Documentation).pc3") '("style" . "") '("unit_code" . "0")
    '("iso" . "1") '("recurse" . "0") '("extract" . "0") '("source" . "1") '("target" . "0")
    '("scope" . "0") '("omit_hidden" . "1") '("files_open" . "1") '("plot_source" . "0")
    '("apply_layout" . "1") '("original_style" . "0") '("transparent" . "0") '("copies" . "1")
    '("shade" . "1") '("shade_name" . "") '("off_layers" . "")
    '("auto_lts" . "0") '("lts_factor" . "1") '("adjust" . "1") '("upside_down" . "0")
    '("center" . "1") '("offset_x" . "0") '("offset_y" . "0") '("custom_media" . "")
    '("media_w" . "297") '("media_h" . "420")
    '("corner" . "0") '("order" . "0") '("sort_tol" . "10") '("reverse" . "0")
    '("confirm_order" . "1")
    '("prefix" . "") '("base" . "") '("suffix" . "") (cons "output_dir" (mpm:default-dir))
    '("lock_folder" . "0") '("per_dwg" . "0") '("overwrite" . "0") '("delay" . "0")
    '("text_tol" . "1") '("row_sep" . "_") '("title_sep" . "-") '("spaces" . "0"))
)

(defun mpm:read-pref (key / value result)
  (if (and (setq value (getenv key)) (/= value ""))
    (progn
      (setq result (vl-catch-all-apply 'read (list value)))
      (if (listp result) result)))
)

(defun mpm:write-pref (key data / value)
  (setq value (vl-prin1-to-string data))
  (if (/= value (getenv key)) (vl-catch-all-apply 'setenv (list key value)))
)

(defun mpm:options (/ values key saved item)
  (setq values (mpm:defaults) saved (mpm:read-pref "MultiPlotMacOptions"))
  (foreach item saved
    (if (and (listp item) (setq key (car item)) (assoc key values) (= 'STR (type (cdr item))))
      (setq values (mpm:put key (cdr item) values))))
  (if (and (/= "2" (mpm:get "scale_mode" values)) (= "250" (mpm:get "denominator" values)))
    (setq values (mpm:put "denominator" "100" values)))
  (if (not (= "1" (mpm:get "lock_folder" values)))
    (setq values (mpm:put "output_dir" (mpm:default-dir) values)))
  values
)

(defun mpm:flag (key values)
  (= "1" (mpm:get key values))
)

(defun mpm:option (key values choices)
  (nth (atoi (mpm:get key values)) choices)
)

(defun mpm:number (key values / value)
  (setq value (mpm:trim (mpm:get key values)))
  (if (/= value "") (distof value 2))
)

(defun mpm:dialog-file (/ path)
  (setq path (mpm:temp-file "mpm-dialog-" nil ".dcl"))
  (mpm:write-lines path mpm:dcl)
)

;; Mac DCL initializes popups and checkboxes from their declared value.
(defun mpm:initial-tile (line options / key-start key-end field current start end)
  (if (and (or (vl-string-search "popup_list {" line) (vl-string-search "toggle {" line))
           (setq key-start (vl-string-search "key = \"" line))
           (setq key-start (+ key-start 7) key-end (vl-string-search "\"" line key-start))
           (setq field (substr line (1+ key-start) (- key-end key-start)))
           (not (member field '("device" "paper")))
           (setq current (mpm:get field options)))
    (progn
      (setq current (itoa (max 0 (atoi current))))
      (if (setq start (vl-string-search "value = \"" line))
        (progn
          (setq start (+ start 9) end (vl-string-search "\"" line start))
          (strcat (substr line 1 start) current (substr line (1+ end))))
        (progn
          (setq end (vl-string-search ";" line key-end))
          (strcat (substr line 1 (1+ end)) " value = \"" current "\";" (substr line (+ end 2))))))
    line)
)

(defun mpm:open-options-dialog (name options / path id)
  (setq path (mpm:temp-file "mpm-options-" nil ".dcl"))
  (if (and (mpm:write-lines path
             (mapcar '(lambda (line) (mpm:initial-tile line options)) mpm:dcl))
           (> (setq id (load_dialog path)) 0)
           (new_dialog name id "" '(-1 -1)))
    (cons id path)
    (progn
      (if (and id (> id 0)) (unload_dialog id))
      (vl-file-delete path)
      nil))
)

(defun mpm:close-options-dialog (dialog)
  (unload_dialog (car dialog))
  (vl-file-delete (cdr dialog))
)

(defun mpm:fill (key rows selection / row)
  (start_list key)
  (foreach row rows (add_list row))
  (end_list)
  (if selection (set_tile key selection))
)

(defun mpm:indices (value)
  (if (mpm:nonblank value)
    (mapcar 'atoi (vl-remove "" (mpm:split value " "))))
)

(defun mpm:indices-string (indices)
  (mpm:join (mapcar 'itoa indices) " ")
)

(defun mpm:set-fields (keys options / key)
  (foreach key keys (set_tile key (mpm:get key options)))
)

(defun mpm:read-fields (keys options / key value)
  (foreach key keys
    (if (setq value (get_tile key)) (setq options (mpm:put key value options))))
  options
)

(defun mpm:preferred (value choices)
  (if (member value choices) (cons value (vl-remove value choices)) choices)
)

(defun mpm:media (options / key data)
  (setq data (mpm:paper-table))
  (if (mpm:flag "iso" options)
    (setq data (vl-remove-if '(lambda (paper) (mpm:prefix-p "ANSI" (car paper))) data)))
  (mpm:preferred (cond ((assoc (mpm:get "paper" options) data)) ((assoc "A3" data))) data)
)

(defun mpm:sheet-fields (options papers)
  (mpm:fill "paper" (mapcar 'car papers) "0")
  (mpm:set-fields '("direction" "scale_mode" "denominator") options)
  (mode_tile "denominator" (if (= "2" (mpm:get "scale_mode" options)) 0 1))
  (action_tile "scale_mode" "(mode_tile \"denominator\" (if (= $value \"2\") 0 1))")
)

(defun mpm:sheet-values (options papers / name)
  (setq options (mpm:read-fields '("direction" "scale_mode" "denominator") options)
        name (car (nth (atoi (get_tile "paper")) papers)))
  (if name (mpm:put "paper" name options) options)
)

(defun mpm:sheet-config (options / mode scale custom w h paper)
  (setq mode (mpm:option "scale_mode" options '("Auto" "Fit" "Fixed"))
        scale (mpm:scale-number (mpm:get "denominator" options))
        custom (mpm:trim (mpm:get "custom_media" options))
        paper (assoc (mpm:get "paper" options) (mpm:paper-table)))
  (cond
    ((and (= mode "Fixed") (or (not scale) (<= scale 0.0)))
     (alert "고정 축척에는 0보다 큰 숫자를 입력하세요. 1:100은 100입니다."))
    ((and (/= custom "")
          (not (and (setq w (mpm:number "media_w" options)) (setq h (mpm:number "media_h" options)) (> w 0.0) (> h 0.0))))
     (alert "사용자 용지의 폭과 높이를 mm로 입력하세요."))
    (T
     (if (/= custom "") (setq paper (list custom w h custom)))
     (list (cons 'paper paper) (cons 'scale-mode mode) (cons 'denominator scale)
           (cons 'direction (mpm:option "direction" options '("Auto" "Landscape" "Portrait"))))))
)

(defun mpm:config (options / config dir copies numbers field n valid shade)
  (setq config (mpm:sheet-config options)
        dir (mpm:absolute (mpm:get "output_dir" options)) copies (mpm:number "copies" options)
        valid T)
  (foreach field '(("lts_factor" . lts-factor) ("adjust" . adjust) ("offset_x" . offset-x)
                   ("offset_y" . offset-y) ("sort_tol" . sort-tol) ("delay" . delay) ("text_tol" . text-tol))
    (if (setq n (mpm:number (car field) options)) (setq numbers (cons (cons (cdr field) n) numbers))
      (setq valid nil)))
  (setq shade (mpm:option "shade" options '("_AsDisplayed" "_Wireframe" "_Hidden" "_VisualStyle" "_Render")))
  (cond
    ((not config) nil)
    ((not (and dir (vl-file-directory-p dir))) (alert "PDF 저장 폴더로 존재하는 경로를 선택하세요."))
    ((not (and copies (= copies (fix copies)) (<= 1 copies 99))) (alert "부수는 1부터 99까지의 정수입니다."))
    ((not (and valid (> (mpm:get 'lts-factor numbers) 0.0) (> (mpm:get 'adjust numbers) 0.0)
               (>= (mpm:get 'sort-tol numbers) 0.0) (>= (mpm:get 'delay numbers) 0.0) (>= (mpm:get 'text-tol numbers) 0.0)))
     (alert "조정 배율, 오차, 지연 시간 및 간격을 숫자로 입력하세요. 배율은 양수입니다."))
    ((and (member shade '("_VisualStyle" "_Render")) (not (mpm:nonblank (mpm:get "shade_name" options))))
     (alert "음영에 사용할 비주얼 스타일 또는 렌더 프리셋 이름을 입력하세요."))
    (T
     (mpm:with-tabs
       (append config numbers
         (list
           (cons 'source (mpm:option "source" options '("Box" "Block" "Picked" "Window" "Extents")))
           (cons 'target (mpm:option "target" options '("Model" "Layout" "Both" "Create")))
           (cons 'scope (mpm:option "scope" options '("All" "Selected" "LayoutSelection")))
           (cons 'inside-layout (= "2" (mpm:get "scope" options)))
           (cons 'omit-hidden (mpm:flag "omit_hidden" options))
           (cons 'extract (mpm:flag "extract" options))
           (cons 'unit-code (mpm:option "unit_code" options '("Auto" "mm" "m" "cm" "in")))
           (cons 'device (mpm:get "device" options)) (cons 'style (mpm:trim (mpm:get "style" options)))
           (cons 'apply-layout (mpm:flag "apply_layout" options)) (cons 'original-style (mpm:flag "original_style" options))
           (cons 'transparent (mpm:flag "transparent" options)) (cons 'copies (fix copies))
           (cons 'shade shade) (cons 'shade-name (mpm:trim (mpm:get "shade_name" options)))
           (cons 'off-layers (vl-remove "" (mapcar 'mpm:trim (mpm:split (mpm:get "off_layers" options) ","))))
           (cons 'auto-lts (mpm:flag "auto_lts" options)) (cons 'upside-down (mpm:flag "upside_down" options))
           (cons 'center (mpm:flag "center" options))
           (cons 'corner (mpm:option "corner" options '("TL" "TR" "BL" "BR")))
           (cons 'order (mpm:option "order" options '("Rows" "SnakeRows" "Columns" "SnakeColumns" "Number" "Selection")))
           (cons 'reverse (mpm:flag "reverse" options)) (cons 'confirm-order (mpm:flag "confirm_order" options))
           (cons 'dir dir) (cons 'per-dwg (mpm:flag "per_dwg" options))
           (cons 'overwrite (mpm:flag "overwrite" options))
           (cons 'prefix (mpm:get "prefix" options)) (cons 'base (mpm:get "base" options))
           (cons 'suffix (mpm:get "suffix" options))
           (cons 'row-sep (mpm:get "row_sep" options)) (cons 'title-sep (mpm:get "title_sep" options))
           (cons 'spaces (mpm:option "spaces" options '("Keep" "Remove" "Underscore" "Dash"))))))))
)

(defun mpm:style-files (/ ext dirs path folder file styles)
  (setq ext (if (= 1 (getvar "PSTYLEMODE")) ".CTB" ".STB")
        dirs (cons (getenv "PrinterStyleSheetDir")
               (mapcar '(lambda (dir) (mpm:join-path dir "Plot Styles")) (mpm:plot-folders))))
  (foreach folder dirs
    (if (and folder (vl-file-directory-p folder))
      (foreach file (vl-directory-files folder nil 1)
        (if (and (not (member file styles)) (= ext (strcase (cond ((vl-filename-extension file)) ("")))))
          (setq styles (cons file styles))))))
  (vl-sort styles '(lambda (a b) (< (strcase a) (strcase b))))
)

(defun mpm:choose-style (id prior / styles index event)
  (if (new_dialog "mpm_style" id "" '(-1 -1))
    (progn
      (setq styles (mpm:preferred prior (mpm:style-files)) index 0)
      (set_tile "style_label" (strcat (if (= 1 (getvar "PSTYLEMODE")) "CTB " "STB ") (itoa (length styles)) "개"))
      (mpm:fill "styles" styles "0")
      (mode_tile "accept" (if styles 0 1))
      (action_tile "accept" "(setq index (atoi (get_tile \"styles\"))) (done_dialog 1)")
      (action_tile "current_style" "(done_dialog 2)")
      (action_tile "no_style" "(done_dialog 3)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq event (start_dialog))
      (cond ((= event 1) (nth index styles)) ((= event 2) "") ((= event 3) "."))))
)

(defun mpm:folder (id current / folder event sample)
  (if (new_dialog "mpm_folder" id "" '(-1 -1))
    (progn
      (set_tile "path" current)
      (action_tile "accept" "(setq folder (mpm:absolute (get_tile \"path\"))) (done_dialog 1)")
      (action_tile "browse" "(done_dialog 2)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq event (start_dialog))
      (if (and (= event 2) (setq sample (getfiled "이 폴더에 있는 파일 선택" (mpm:join-path current "") "" 16)))
        (setq folder (vl-filename-directory sample) event 1))
      (if (= event 1)
        (if (and folder (vl-file-directory-p folder)) folder (alert "존재하는 폴더 경로를 입력하세요.")))))
)

(defun mpm:choose-list (id label rows initial reading / selected result)
  (if (new_dialog "mpm_list" id "" '(-1 -1))
    (progn
      (set_tile "list_label" label)
      (mpm:fill "rows" rows (mpm:indices-string initial))
      (mode_tile "inspect" (if reading 0 1))
      (action_tile "accept" "(setq selected (mpm:indices (get_tile \"rows\"))) (done_dialog 1)")
      (action_tile "inspect" "(setq selected (mpm:indices (get_tile \"rows\"))) (done_dialog 2)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq result (start_dialog))
      (cons result selected)))
)

(defun mpm:dwg-path (path / file)
  (if (and (setq file (mpm:absolute path))
           (= ".DWG" (strcase (cond ((vl-filename-extension file)) (""))))
           (findfile file))
    file)
)

(defun mpm:dwgs-in-folder (folder recurse visited / found path sub file)
  (if (and (not (member folder visited)) (< (length visited) 20))
    (progn
      (foreach file (vl-sort (vl-directory-files folder nil 1) '(lambda (a b) (< (strcase a) (strcase b))))
        (if (setq path (mpm:dwg-path (mpm:join-path folder file))) (setq found (cons path found))))
      (setq found (reverse found))
      (if recurse
        (foreach sub (vl-remove "." (vl-remove ".." (vl-directory-files folder nil -1)))
          (if (not (mpm:prefix-p "." sub))
            (setq found (append found (mpm:dwgs-in-folder (mpm:join-path folder sub) T (cons folder visited)))))))))
  found
)

(defun mpm:add-files (files more / saved path)
  (foreach path more
    (if (and (setq saved (mpm:dwg-path path)) (not (vl-some '(lambda (prior) (mpm:same-path saved prior)) files)))
      (setq files (append files (list saved)))))
  files
)

(defun mpm:rows-from (files indices / index rows)
  (foreach index indices
    (if (and (>= index 0) (< index (length files))) (setq rows (cons (nth index files) rows))))
  (reverse rows)
)

(defun mpm:without-indices (files indices / row index kept)
  (setq index 0)
  (foreach row files
    (if (not (member index indices)) (setq kept (cons row kept)))
    (setq index (1+ index)))
  (reverse kept)
)

(defun mpm:move-files (files selected op / picked kept before at count)
  (if (not selected) files
    (progn
      (setq picked (mpm:rows-from files selected) kept (mpm:without-indices files selected) count (length kept)
            at (cond ((eq op 'first) 0) ((eq op 'last) count)
                     ((eq op 'up) (max 0 (1- (car selected))))
                     (T (min count (1+ (car selected))))))
      (repeat at (setq before (cons (car kept) before) kept (cdr kept)))
      (append (reverse before) picked kept)))
)

(defun mpm:load-list (files replace / filename saved)
  (if (setq filename (getfiled "DWG 목록 열기" "" "txt" 16))
    (progn
      (setq saved (mpm:add-files nil (mpm:read-lines filename)))
      (if saved (if replace saved (mpm:add-files files saved))
        (progn (alert "목록에 접근 가능한 DWG 경로가 없습니다.") files)))
    files)
)

(defun mpm:save-list (files / dest)
  (if (and files (setq dest (getfiled "DWG 목록 저장" "MultiPlotMac_DWG.txt" "txt" 1)))
    (if (not (mpm:write-lines dest files)) (alert "목록을 저장할 수 없습니다.")))
)

(defun mpm:dwls-from (directories / dir file candidate result)
  (foreach dir directories
    (if (and dir (vl-file-directory-p dir))
      (foreach file (vl-directory-files dir "*.dwl2" 1)
        (if (setq candidate (mpm:dwg-path (mpm:join-path dir (strcat (vl-filename-base file) ".dwg"))))
          (setq result (mpm:add-files result (list candidate)))))))
  result
)

(defun mpm:opened-files (files / current seen candidate directory dirs)
  (setq current (mpm:current-path)
        seen (mpm:add-files (vl-bb-ref 'mpm-seen-dwg) (if current (list current))))
  (vl-bb-set 'mpm-seen-dwg seen)
  (foreach candidate (append seen files)
    (setq directory (vl-filename-directory candidate))
    (if (not (member directory dirs)) (setq dirs (cons directory dirs))))
  (mpm:add-files (if current (list current)) (mpm:dwls-from dirs))
)

(defun mpm:main-file-modes (files indices / key)
  (foreach key '("clear" "az" "file_reverse" "list_save")
    (mode_tile key (if files 0 1)))
  (foreach key '("first" "up" "down" "last" "file_del" "open_one")
    (mode_tile key (if indices 0 1)))
)

(defun mpm:show-file-info (files indices / file)
  (setq file (if indices (nth (car indices) files)))
  (set_tile "file_info" (if file (mpm:short-label (strcat (vl-filename-base file) ".dwg") 23) "")))

(defun mpm:main-files (files)
  (mpm:fill "files"
    (if files (mapcar '(lambda (file) (strcat (vl-filename-base file) ".dwg")) files) '(" ")) nil)
  (mode_tile "files" (if files 0 1))
  (set_tile "file_info" (if files "DWG를 선택하세요." ""))
  (mpm:main-file-modes files nil)
)

(defun mpm:main-blocks (registry)
  (mpm:fill "blocks"
    (if registry (mapcar '(lambda (entry) (mpm:get 'name (cdr entry))) registry) '(" ")) nil)
  (mode_tile "blocks" (if registry 0 1))
  (mode_tile "reg_del" 1)
)

(defun mpm:main-status (files registry selected-count expanded)
  (if expanded (set_tile "files_caption" (strcat (itoa (length files)) "개 DWG")))
  (set_tile "status"
    (strcat (mpm:short-label (getvar "DWGNAME") 33) "   |   목록 " (itoa (length files)) "개   |   등록 블록 "
            (itoa (length registry)) "종   |   선택 도곽 " (itoa selected-count) "장"))
)

(defun mpm:edit-file-list (files indices operation)
  (cond
    ((member operation '(first up down last)) (mpm:move-files files indices operation))
    ((eq operation 'remove) (mpm:without-indices files indices))
    ((eq operation 'clear) nil)
    ((eq operation 'reverse) (reverse files))
    (T
     (mapcar '(lambda (i) (nth i files))
       (vl-sort-i files '(lambda (a b) (< (strcase (vl-filename-base a)) (strcase (vl-filename-base b))))))))
)

(defun mpm:main-dialog (options files registry templates selected-count device-catalog
                         / papers devices keys actions action event index expanded dialog indices)
  (setq expanded (mpm:flag "files_open" options))
  (if (setq dialog (mpm:open-options-dialog (if expanded "mpm_main" "mpm_main_folded") options))
    (progn
      (setq papers (mpm:media options) devices (mpm:preferred (mpm:get "device" options) device-catalog)
            keys '("style" "unit_code" "iso" "extract" "source" "target" "scope" "omit_hidden"
                   "plot_source" "order" "confirm_order")
            indices nil)
      (if expanded
        (progn
          (setq keys (cons "recurse" keys))
          (mpm:main-files files)
          (action_tile "files"
            "(setq indices (if files (mpm:indices $value))) (mpm:main-file-modes files indices) (mpm:show-file-info files indices)")
          (foreach action '(("first" . first) ("up" . up) ("down" . down) ("last" . last)
                            ("file_del" . remove) ("clear" . clear) ("az" . sort) ("file_reverse" . reverse))
            (action_tile (car action) (strcat
              "(setq files (mpm:edit-file-list files indices '" (vl-symbol-name (cdr action)) ") indices nil)"
              "(mpm:main-files files) (mpm:main-status files registry selected-count expanded)")))))
      (mpm:main-blocks registry)
      (mpm:fill "title_blocks"
        (if templates (mapcar '(lambda (entry) (mpm:get 'name (cdr entry))) templates) '(" ")) nil)
      (mode_tile "title_blocks" (if templates 0 1))
      (mpm:fill "device" devices "0")
      (mpm:sheet-fields options papers)
      (mpm:set-fields keys options)
      (set_tile "save_info" (mpm:short-label (mpm:get "output_dir" options) 43))
      (mpm:main-status files registry selected-count expanded)
      (action_tile "blocks" "(setq index (car (mpm:indices $value))) (mode_tile \"reg_del\" (if index 0 1))")
      (action_tile "reg_del"
        "(if index (progn (setq registry (mpm:without-indices registry (list index)) index nil) (mpm:main-blocks registry) (mpm:main-status files registry selected-count expanded)))")
      (action_tile "iso"
        "(setq options (mpm:put \"iso\" $value (mpm:sheet-values options papers)) papers (mpm:media options)) (mpm:fill \"paper\" (mapcar 'car papers) \"0\")")
      (setq actions
        '(("plot" . 1) ("help" . 4) ("recenter" . 38)
          ("register" . 20) ("title_config" . 22)
          ("box_draw" . 23) ("box_make" . 24) ("box_del" . 25)
          ("pick" . 26) ("review" . 27) ("sheet_options" . 28)
          ("style_pick" . 29) ("advanced" . 30) ("sort" . 31) ("output" . 32)
          ("files_fold" . 34) ("cancel" . 0)))
      (if expanded
        (setq actions (append actions
          '(("file_add" . 5) ("folder_add" . 6) ("opened" . 7)
            ("list_save" . 16) ("list_load" . 17) ("list_append" . 18) ("open_one" . 19)))))
      (foreach action actions
        (action_tile (car action) (strcat
          "(setq options (mpm:read-fields keys (mpm:sheet-values options papers))"
          " options (mpm:put \"device\" (nth (atoi (get_tile \"device\")) devices) options))"
          "(done_dialog " (itoa (cdr action)) ")")))
      (setq event (start_dialog))
      (mpm:close-options-dialog dialog)
      (list event options indices files registry))
    (list 0 options indices files registry))
)

(defun mpm:settings-panel (name keys options extras / action event dialog)
  (if (setq dialog (mpm:open-options-dialog name options))
    (progn
      (mpm:set-fields keys options)
      (foreach action (cons '("accept" . 1) extras)
        (action_tile (car action)
          (strcat "(setq options (mpm:read-fields keys options)) (done_dialog " (itoa (cdr action)) ")")))
      (action_tile "cancel" "(done_dialog 0)")
      (setq event (start_dialog))
      (mpm:close-options-dialog dialog)
      (cons event options))
    (cons 0 options))
)

(defun mpm:title-panel (options registry templates / keys names event data list-name index key dialog)
  (setq keys '("text_tol" "row_sep" "title_sep" "spaces") event 1)
  (while (and (> event 0) (setq dialog (mpm:open-options-dialog "mpm_titles" options)))
    (setq names (mapcar '(lambda (entry) (mpm:get 'name (cdr entry))) templates) index 0)
    (mpm:fill "title_names" names "0")
    (mpm:set-fields keys options)
    (mode_tile "title_del" (if templates 0 1))
    (action_tile "accept" "(setq options (mpm:read-fields keys options)) (done_dialog 0)")
    (action_tile "cancel" "(done_dialog 0)")
    (action_tile "title_add" "(setq options (mpm:read-fields keys options)) (done_dialog 2)")
    (action_tile "title_del" "(setq index (atoi (get_tile \"title_names\"))) (done_dialog 3)")
    (setq event (start_dialog))
    (mpm:close-options-dialog dialog)
    (cond
      ((= event 2)
       (setq data (vl-catch-all-apply 'mpm:register-meta nil))
       (if (and data (not (vl-catch-all-error-p data)))
         (progn
           (setq key (car data) list-name (mpm:get 'name (cdr data))
                 templates (mpm:put key (vl-remove (assoc 'entity (cdr data)) (cdr data)) templates)
                 options (mpm:put "extract" "1" options))
           (if (not (mpm:registered-p list-name registry))
             (setq registry (mpm:put key (list (cons 'name list-name)) registry))))))
      ((= event 3)
       (if (setq data (nth index templates)) (setq templates (vl-remove data templates))))))
  (list options registry templates)
)

(defun mpm:sheet-panel (options override / papers event dialog)
  (if override
    (setq options
      (mpm:put "paper" (car (mpm:get 'paper override))
            (mpm:put "scale_mode" (itoa (vl-position (mpm:get 'scale-mode override) '("Auto" "Fit" "Fixed")))
              (mpm:put "direction" (itoa (vl-position (mpm:get 'direction override) '("Auto" "Landscape" "Portrait")))
                (if (mpm:get 'denominator override)
                  (mpm:put "denominator" (rtos (mpm:get 'denominator override) 2 4) options) options))))))
  (if (setq dialog (mpm:open-options-dialog "mpm_sheet" options))
    (progn
      (setq papers (mpm:media options))
      (set_tile "sheet_info" "이 도곽에만 적용됩니다.")
      (mpm:sheet-fields options papers)
      (action_tile "accept" "(setq options (mpm:sheet-values options papers)) (done_dialog 1)")
      (action_tile "reset" "(done_dialog 2)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq event (start_dialog))
      (mpm:close-options-dialog dialog)
      (cond ((= event 1) (mpm:sheet-config options)) ((= event 2) 'Default))))
)

(defun mpm:pick-layouts (id config registry / tabs choice)
  (setq tabs (layoutlist))
  (if tabs
    (progn
      (setq choice (mpm:choose-list id "출력할 배치를 선택하세요." tabs nil nil))
      (if (and (= 1 (car choice)) (cdr choice))
        (mpm:all-frames (mpm:put 'tabs (mpm:rows-from tabs (cdr choice)) config) registry))))
)

(defun mpm:select-source (id config registry / source scope target existing result origin)
  (setq source (mpm:get 'source config) scope (mpm:get 'scope config) target (mpm:get 'target config))
  (cond
    ((= source "Window") (mpm:window-frames))
    ((= scope "LayoutSelection")
     (if (= "Model" (getvar "CTAB")) (alert "배치 탭에서 배치 안 도곽을 선택하세요.")
       (mpm:pick-frames config registry)))
    ((and (= target "Layout") (= scope "Selected")) (mpm:pick-layouts id config registry))
    ((and (= target "Both") (= scope "Selected"))
     (setq origin (getvar "CTAB"))
     (if (/= origin "Model") (setvar "CTAB" "Model"))
     (setq existing (vl-catch-all-apply 'mpm:pick-frames (list config registry)))
     (if (/= origin (getvar "CTAB")) (setvar "CTAB" origin))
     (setq result (mpm:pick-layouts id config registry))
     (if (vl-catch-all-error-p existing) result (append existing result)))
    (T (mpm:pick-frames config registry)))
)

(defun mpm:opened-panel (id files / rows selected)
  (setq rows (mpm:opened-files files))
  (if rows
    (progn
      (setq selected (mpm:choose-list id "현재 도면 및 잠금이 확인된 DWG" rows nil nil))
      (if (= 1 (car selected)) (mpm:rows-from rows (cdr selected))))
    (alert "저장된 열린 DWG를 찾을 수 없습니다. 파일 선택으로 경로를 추가할 수 있습니다."))
)

(defun mpm:help ()
  (alert
    (strcat "MultiPlot(다중플롯) for Mac   |   AutoCAD 2026 for Mac\n\n"
      "1. 모형에서 대표 블록 등록을 눌러 도곽 하나를 선택합니다. 등록 블록 모드에서 이름이 같은 삽입본을 모두 검색합니다.\n"
      "2. 용지·축척과 CTB/STB를 정한 뒤 현재 도면 또는 DWG 목록을 선택하고 플롯을 누릅니다. 도면 목록은 화살표로 접거나 펼칠 수 있습니다.\n"
      "3. Plot_Box는 PLOT_BOX로 시작하는 레이어의 사각 폴리선을 사용합니다. 모형/배치에서 직접 선택하거나 두 점으로 지정할 수도 있습니다.\n"
      "4. 순서 보기에서 CAD 화면의 번호와 연결선을 확인합니다. Enter로 계속하고 Esc로 설정에 돌아갑니다. 열 지그재그는 가장 왼쪽 열부터 매 열을 위에서 아래로 읽습니다.\n"
      "5. 도곽마다 PDF 파일을 저장합니다. 창 중앙정렬을 누르면 설정창을 도면 영역 중앙으로 옮깁니다.\n\n"
      "실행 명령 PPP"))
)

(defun mpm:short-label (value limit / i used char)
  (setq i 1 used 0)
  (while (and (<= i (strlen value)) (< used limit))
    (setq char (substr value i 1)
          used (+ used (if (> (ascii char) 127) 2 1))
          i (1+ i)))
  (if (<= i (strlen value)) (strcat (substr value 1 (1- i)) "…") value)
)

(defun mpm:frame-center (frame / box)
  (setq box (mpm:get 'box frame))
  (list (* 0.5 (+ (car box) (caddr box)))
        (* 0.5 (+ (cadr box) (cadddr box))) 0.0)
)

(defun mpm:route-segment (a b lines)
  (cons (trans b 2 1) (cons (trans a 2 1) lines))
)

(defun mpm:route-digits (number point size lines / digits segments index offset part end a b)
  (setq digits '((0 1 2 3 4 5) (1 2) (0 1 6 4 3) (0 1 6 2 3) (5 6 1 2)
                (0 5 6 2 3) (0 5 6 4 2 3) (0 1 2) (0 1 2 3 4 5 6) (0 1 2 3 5 6))
        segments '(((0 2) (1 2)) ((1 2) (1 1)) ((1 1) (1 0)) ((0 0) (1 0))
                   ((0 1) (0 0)) ((0 2) (0 1)) ((0 1) (1 1)))
        index 1 offset 0.0 number (itoa number))
  (repeat (strlen number)
    (foreach part (nth (atoi (substr number index 1)) digits)
      (setq end (nth part segments) a (car end) b (cadr end)
            lines (mpm:route-segment
                    (list (+ (car point) offset (* size (car a))) (+ (cadr point) (* size (cadr a))) (caddr point))
                    (list (+ (car point) offset (* size (car b))) (+ (cadr point) (* size (cadr b))) (caddr point))
                    lines)))
    (setq index (1+ index) offset (+ offset (* size 1.55))))
  lines
)

(defun mpm:draw-route (items / item size label previous point dest bearing arrow side number-lines route-lines)
  (setq size (* (getvar "VIEWSIZE") 0.009))
  (foreach item items
    (setq point (trans (mpm:frame-center (cdr item)) 0 2)
          label (list (+ (car point) (* size 0.65)) (+ (cadr point) size) (caddr point))
          number-lines (mpm:route-digits (car item) label size number-lines))
    (if (and previous (> (distance previous point) (* size 2.0)))
      (progn
        (setq route-lines (mpm:route-segment previous point route-lines)
              bearing (angle previous point)
              dest (mapcar '(lambda (a b) (/ (+ a b) 2.0)) previous point)
              arrow (polar dest (+ bearing pi) (* size 1.7)))
        (foreach side (list (+ bearing (* 0.5 pi)) (- bearing (* 0.5 pi)))
          (setq route-lines (mpm:route-segment dest (polar arrow side (* size 0.62)) route-lines)))))
    (setq route-lines (mpm:route-segment (polar point 0.0 (* size 0.48)) (polar point pi (* size 0.48)) route-lines)
          route-lines (mpm:route-segment (polar point (* 0.5 pi) (* size 0.48)) (polar point (* 1.5 pi) (* size 0.48)) route-lines)
          previous point))
  (if route-lines (grvecs (cons 4 (reverse route-lines))))
  (if number-lines (grvecs (cons 2 (reverse number-lines))))
)

(defun mpm:route-tabs (frames / frame tab number row group groups)
  (setq number 0)
  (foreach frame frames
    (setq number (1+ number) tab (mpm:get 'tab frame)
          row (cons number frame) group (assoc tab groups))
    (setq groups (if group (subst (cons tab (cons row (cdr group))) group groups)
                  (append groups (list (list tab row))))))
  (mapcar '(lambda (entry) (cons (car entry) (reverse (cdr entry)))) groups)
)

(defun mpm:route-window (items / points item box pad min-pad)
  (foreach item items
    (setq points (append (mpm:points (mpm:get 'box (cdr item))) points)))
  (setq box (mpm:box points)
        pad (* 0.09 (max (mpm:width box) (mpm:height box)))
        min-pad (* (getvar "VIEWSIZE") 0.0001)
        pad (max pad min-pad))
  (list (trans (list (- (car box) pad) (- (cadr box) pad) 0.0) 0 1)
        (trans (list (+ (caddr box) pad) (+ (cadddr box) pad) 0.0) 0 1))
)

(defun mpm:route-on-drawing (frames accept-label / tabs previous-tab previous-vp saved
                               group points zoomed viewport result answer)
  (setq tabs (mpm:route-tabs frames)
        previous-tab (getvar "CTAB") previous-vp (getvar "CVPORT")
        saved (mpm:change-var "CMDECHO" 0 nil))
  (setq result
    (vl-catch-all-apply
      '(lambda ()
         (setq answer 'Continue)
         (while (and tabs (eq answer 'Continue))
           (setq group (car tabs) tabs (cdr tabs) zoomed nil viewport nil)
           (if (/= (getvar "CTAB") (car group)) (setvar "CTAB" (car group)))
           (if (and (/= (car group) "Model") (> (getvar "CVPORT") 1) (mpm:idle-p))
             (progn
               (setq viewport (getvar "CVPORT"))
               (command-s "_.PSPACE")))
           (if (mpm:idle-p)
             (progn
               (setq points (mpm:route-window (cdr group)))
               (command-s "_.ZOOM" "_Window" "_non" (car points) "_non" (cadr points))
               (setq zoomed T)))
           (mpm:draw-route (cdr group))
           (initget "Back")
           (setq answer (getkword
             (strcat "\n" (car group) " 플롯 순서 · Enter "
                     (if tabs "다음 배치" accept-label)
                     " / Esc 돌아가기 [Back]: ")))
           (redraw)
           (if (and zoomed (mpm:idle-p)) (command-s "_.ZOOM" "_Previous"))
           (setq zoomed nil)
           (if viewport (vl-catch-all-apply 'setvar (list "CVPORT" viewport)))
           (setq viewport nil answer (if (not answer) 'Continue answer)))
         answer) nil))
  (redraw)
  (if (and zoomed (mpm:idle-p)) (vl-catch-all-apply 'command-s (list "_.ZOOM" "_Previous")))
  (if viewport (vl-catch-all-apply 'setvar (list "CVPORT" viewport)))
  (if (/= (getvar "CTAB") previous-tab) (vl-catch-all-apply 'setvar (list "CTAB" previous-tab)))
  (if (and (/= "Model" previous-tab) (> previous-vp 1) (/= previous-vp (getvar "CVPORT")))
    (vl-catch-all-apply 'setvar (list "CVPORT" previous-vp)))
  (mpm:restore saved)
  (cond ((vl-catch-all-error-p result)
         (if (not (wcmatch (strcase (vl-catch-all-error-message result)) "*CANCEL*,*QUIT*,*BREAK*,*취소*"))
           (prompt (strcat "\nPPP 도면 순서 표시 오류. " (vl-catch-all-error-message result))))
         nil)
        ((eq result 'Continue) T))
)

(defun mpm:order-key (config)
  (mapcar '(lambda (key) (mpm:get key config))
    '(source target scope tabs order corner reverse sort-tol model-mm omit-hidden))
)

(defun mpm:apply-order (frames manual / applied remaining key item entries)
  (if (not manual) frames
    (progn
      (setq entries (mapcar '(lambda (frame) (cons (mpm:frame-id frame) frame)) frames)
            remaining entries)
      (foreach key manual
        (if (setq item (assoc key remaining))
          (setq applied (cons (cdr item) applied)
                remaining (mpm:without-indices remaining (list (vl-position item remaining))))))
      (append (reverse applied) (mapcar 'cdr remaining))))
)

(defun mpm:run-current (frames config / base folder)
  (setq base (mpm:base-for config))
  (cond
    ((= "Create" (mpm:get 'target config)) (mpm:make-layouts frames config))
    ((setq folder (mpm:output-folder config (mpm:get 'dir config) base))
     (mpm:render frames config folder base))
    (T (alert "PDF를 저장할 폴더를 만들 수 없습니다.")))
  (princ)
)

(defun mpm:queue-config-ok (config files registry)
  (cond
    ((or (/= "All" (mpm:get 'scope config)) (member (mpm:get 'source config) '("Picked" "Window")))
     (alert "목록 출력은 전체 도곽 범위에서 등록 블록, Plot_Box 또는 최대 영역을 선택하세요.") nil)
    ((= "Create" (mpm:get 'target config))
     (alert "배치 생성은 현재 도면에서 실행합니다.") nil)
    ((and (= "Block" (mpm:get 'source config)) (member "Model" (mpm:get 'tabs config)) (not registry))
     (alert "대표 도곽 블록을 등록하세요.") nil)
    ((vl-some '(lambda (file) (not (findfile file))) files)
     (alert "목록에 이동되었거나 접근할 수 없는 DWG가 있습니다.") nil)
    (T T))
)

(defun mpm:control (/ *error* id dcl options files selected registry templates picked overrides
                       event response ended config run frames automatic chosen index fresh path frame
                       file selected-file device-catalog manual manual-key key mpm:session-active)
  (defun *error* (message)
    (if (and id (> id 0)) (unload_dialog id))
    (if dcl (vl-file-delete dcl))
    (if message (prompt (strcat "\nPPP " message)))
    (princ))
  (setq dcl (mpm:dialog-file) options (mpm:options)
        files (vl-bb-ref 'mpm-ui-files)
        device-catalog (mpm:preferred (mpm:get "device" options) (mpm:devices))
        device-catalog (if (member (mpm:get "device" options) device-catalog)
                         device-catalog (cons (mpm:get "device" options) device-catalog))
        mpm:session-active T
        registry (mpm:read-pref "MultiPlotMacBlocks")
        templates (mpm:read-pref "MultiPlotMacTitles")
        picked (mpm:get 'picked mpm:document-session)
        overrides (mpm:get 'overrides mpm:document-session)
        manual (mpm:get 'manual mpm:document-session)
        manual-key (mpm:get 'manual-key mpm:document-session))
  (if (and dcl (> (setq id (load_dialog dcl)) 0))
    (progn
      (while (not ended)
        (setq response (mpm:main-dialog options files registry templates (length picked) device-catalog))
        (setq event (car response) options (cadr response) selected (caddr response)
              files (cadddr response) registry (nth 4 response))
        (if (and (= event 1) (mpm:flag "plot_source" options)) (setq event 2))
        (cond
          ((<= event 0) (setq ended T))
          ((= event 38) nil) ; Reopen the settings at the centered position.
          ((= event 34)
           (setq options (mpm:put "files_open" (if (mpm:flag "files_open" options) "0" "1") options)))
          ((and (= event 2) (not files))
           (setq options (mpm:put "files_open" "1" options))
           (alert "출력할 DWG를 도면 목록에 추가하세요."))
          ((member event '(1 2 26 27 28))
           (if (setq config (mpm:config options))
             (cond
               ((= event 2)
                (if (mpm:queue-config-ok config files registry)
                  (setq run 'Batch ended T)))
               ((= event 26)
                (setq fresh (vl-catch-all-apply 'mpm:select-source (list id config registry)))
                (if (and fresh (not (vl-catch-all-error-p fresh)))
                  (progn
                    (setq picked fresh manual nil manual-key nil)
                    (if (and (= "All" (mpm:get 'scope config))
                             (not (member (mpm:get 'source config) '("Picked" "Window"))))
                      (setq options (mpm:put "scope" "1" options))))))
               (T
                (setq automatic (mpm:current-frames config registry templates picked overrides)
                      key (mpm:order-key config)
                      frames (mpm:apply-order automatic (if (equal key manual-key) manual)))
                (if (not frames)
                  (alert "출력할 도곽을 찾지 못했습니다. 대표 블록 등록, Plot_Box 또는 도곽 선택을 확인하세요.")
                  (cond
                    ((= event 27)
                     (mpm:route-on-drawing frames "설정으로 돌아가기"))
                    ((= event 1)
                     (if (or (not (mpm:get 'confirm-order config))
                             (mpm:route-on-drawing frames "플롯"))
                       (setq run 'Current ended T)))
                    ((= event 28)
                     (setq chosen (mpm:choose-list id "개별 용지·축척을 적용할 도곽을 선택하세요."
                                    (mpm:frame-labels frames config) nil nil))
                     (if (and (= 1 (car chosen)) (cdr chosen))
                       (progn
                         (setq frame (nth (cadr chosen) frames) index (mpm:frame-id frame)
                               fresh (mpm:sheet-panel options (mpm:get index overrides)))
                         (if fresh (setq overrides (mpm:put index (if (not (eq fresh 'Default)) fresh) overrides))))))))))))
          ((= event 4) (mpm:help))
          ((= event 5)
           (if (setq file (getfiled "출력 목록에 추가할 DWG" (getvar "DWGPREFIX") "dwg" 16))
             (setq files (mpm:add-files files (list file)))))
          ((= event 6)
           (if (setq path (mpm:folder id (cond ((mpm:absolute (getvar "DWGPREFIX"))) ((mpm:default-dir)))))
             (setq files (mpm:add-files files (mpm:dwgs-in-folder path (mpm:flag "recurse" options) nil)))))
          ((= event 7) (setq files (mpm:add-files files (mpm:opened-panel id files))))
          ((= event 16) (mpm:save-list files))
          ((member event '(17 18)) (setq files (mpm:load-list files (= event 17)) selected nil))
          ((and (= event 19) selected)
           (setq file (nth (car selected) files))
           (if (and (mpm:dwg-path file) (not (mpm:same-path file (mpm:current-path))))
             (setq run 'Open selected-file file ended T)))
          ((= event 20)
           (setq fresh (vl-catch-all-apply 'mpm:register (list registry)))
           (if (not (vl-catch-all-error-p fresh))
             (setq registry fresh options (mpm:put "source" "1" options))))
          ((= event 22)
           (setq fresh (mpm:title-panel options registry templates)
                 options (car fresh) registry (cadr fresh) templates (caddr fresh)))
          ((member event '(23 24))
           (setq fresh (vl-catch-all-apply (if (= event 23) 'mpm:window-frames 'mpm:boxes-like) nil))
           (if (and fresh (not (vl-catch-all-error-p fresh)))
             (progn (mpm:add-plot-boxes fresh) (setq options (mpm:put "source" "0" options)))))
          ((= event 25) (vl-catch-all-apply 'mpm:delete-plot-boxes nil))
          ((= event 29)
           (if (setq fresh (mpm:choose-style id (mpm:get "style" options)))
             (setq options (mpm:put "style" fresh options))))
          ((= event 30)
           (setq fresh (mpm:settings-panel "mpm_advanced"
                         '("apply_layout" "original_style" "transparent" "copies" "shade" "shade_name"
                           "off_layers" "auto_lts" "lts_factor" "adjust" "upside_down" "center" "offset_x"
                           "offset_y" "custom_media" "media_w" "media_h")
                         options '(("off_pick" . 2)))
                 options (cdr fresh))
           (if (= (car fresh) 2)
             (progn
               (setq fresh (vl-catch-all-apply 'mpm:off-layer-pick nil))
               (if (and fresh (not (vl-catch-all-error-p fresh)))
                 (setq options (mpm:put "off_layers" fresh options))))))
          ((= event 31)
           (setq options (cdr (mpm:settings-panel "mpm_sort" '("corner" "order" "sort_tol" "reverse" "confirm_order") options nil))))
          ((= event 32)
           (setq fresh (mpm:settings-panel "mpm_output"
                         '("prefix" "base" "suffix" "output_dir" "lock_folder" "per_dwg" "overwrite" "delay")
                         options '(("destination" . 2))) options (cdr fresh))
           (if (and (= (car fresh) 2) (setq path (mpm:folder id (mpm:get "output_dir" options))))
             (setq options (mpm:put "output_dir" path options))))
        ))
      (unload_dialog id) (setq id nil)
      (vl-file-delete dcl) (setq dcl nil)
      (mpm:write-pref "MultiPlotMacOptions" options)
      (mpm:write-pref "MultiPlotMacBlocks" registry)
      (mpm:write-pref "MultiPlotMacTitles" templates)
      (vl-bb-set 'mpm-ui-files files)
      (setq mpm:document-session
        (list (cons 'picked picked) (cons 'overrides overrides)
              (cons 'manual manual) (cons 'manual-key manual-key)))
      (cond
        ((eq run 'Current) (mpm:run-current frames config))
        ((eq run 'Batch) (mpm:launch-queue files registry templates config (mpm:get 'dir config)))
        ((and (eq run 'Open) (= 0 (logand 15 (getvar "CMDACTIVE"))))
         (mpm:launch-open selected-file))))
    (progn
      (if dcl (vl-file-delete dcl))
      (alert "MultiPlot(다중플롯) for Mac 설정 창을 열 수 없습니다.")))
  (princ)
)

(defun mpm:launch-open (file / script)
  (setq script (mpm:temp-file "mpm-open-" nil ".scr"))
  (if (and (mpm:dwg-path file) (mpm:write-lines script
        (list "_.OPEN" (strcat (chr 34) file (chr 34)) "(princ)" "(princ)" "")))
    (command "_.SCRIPT" script))
  (princ)
)

;; Retire the two command aliases from an already loaded earlier edition.
(if (and ysmp:owns-ppp (car (atoms-family 1 '("YSMP:WORKER-CODE"))))
  (setq c:YSMP nil c:YSMPCLI nil))

(defun c:PPP ()
  (if (and (not mpm:session-active) (= 0 (logand 15 (getvar "CMDACTIVE"))))
    (mpm:control)
    (prompt "\n진행 중인 CAD 명령이나 플롯이 끝난 뒤 PPP를 실행하세요."))
  (princ)
)

(princ "\nMultiPlot(다중플롯) for Mac | 실행 명령 PPP")
(princ)
