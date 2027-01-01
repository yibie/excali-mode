;;; excali-board-object.el --- Live reference cards -*- lexical-binding: t; -*-

;; Copyright (C) 2026 yibie
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; References are inert JSON.  Only code explicitly attached to this board
;; can resolve them.  Neither history nor serialization sees preview data.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'excali)
(require 'excali-elbow)

(defvar-local excali-board--providers nil)
(defvar-local excali-board--previews nil)

(defconst excali-board--unavailable
  '(:title "Reference" :blocks [["Source unavailable" 0 []]])
  "Fallback for inactive or unresolved references.")

(defun excali-board-object-reference (provider space scope key)
  "Build a stable PROVIDER reference in SPACE with SCOPE and KEY.
All four arguments are nonempty strings, never code or buffer positions."
  (unless (cl-every (lambda (s) (and (stringp s) (not (string-empty-p s))))
                    (list provider space scope key))
    (user-error "Incomplete board reference"))
  `((version . 1) (provider . ,provider) (space . ,space)
    (scope . ,scope) (key . ,key)))

(defun excali-board--object (element)
  "Return ELEMENT's canonical reference, ignoring unknown document data."
  (let* ((data (excali--get element 'customData))
         (ref (and (listp data) (alist-get 'excaliObject data))))
    (when (and (consp ref) (eql 1 (alist-get 'version ref))
               (cl-every (lambda (key)
                           (let ((value (alist-get key ref)))
                             (and (stringp value) (not (string-empty-p value)))))
                         '(provider space scope key)))
      (excali-board-object-reference
       (alist-get 'provider ref) (alist-get 'space ref)
       (alist-get 'scope ref) (alist-get 'key ref)))))

(defun excali-board--object-preview (card)
  "Return CARD's transient preview without querying any provider."
  (when-let* ((ref (excali-board--object card)))
    (or (and excali-board--previews (gethash ref excali-board--previews))
        excali-board--unavailable)))

(defun excali-board-object-selection ()
  "Return references in selection order, or nil for mixed selections."
  (let* ((shapes (seq-remove #'excali--bound-text-p excali--selection))
         (refs (mapcar #'excali-board--object shapes)))
    (unless (memq nil refs) refs)))

(defun excali-board-selection-ids ()
  "Return the selected occurrence IDs, independent of object identity."
  (mapcar (lambda (el) (excali--get el 'id)) excali--selection))

;;;; Explicit provider connections

(defun excali-board--bound-ref (arrow end)
  "Read the live card reference bound to ARROW at END."
  (when-let* ((binding (excali--get arrow end))
              ((consp binding))
              (card (excali--element-by-id (alist-get 'elementId binding)))
              ((not (excali--get card 'isDeleted))))
    (excali-board--object card)))

(defun excali-board-connection ()
  "Describe a selected directed arrow between two reference cards.
Return nil for a mixed selection, ambiguous direction or locked arrow.
The optional :token is opaque provider data, never an instruction.
This read consults only the scene, not the provider."
  (when-let* ((selected (car excali--selection))
              (arrow (if (excali--bound-text-p selected)
                         (excali--container-of selected) selected))
              ((excali--arrow-p arrow))
              ((not (or (excali--get arrow 'isDeleted) (excali--get arrow 'locked))))
              (start (excali-board--bound-ref arrow 'startBinding))
              (end (excali-board--bound-ref arrow 'endBinding))
              ((not (equal start end))))
    (let* ((head (excali--get arrow 'endArrowhead))
           (tail (excali--get arrow 'startArrowhead))
           (text (excali--bound-text-of arrow))
           (data (excali--get arrow 'customData))
           (mark (and (listp data) (assq 'excaliRelation data)))
           (label (or (excali--get text 'originalText) (excali--get text 'text) "")))
      (when (and (not (and head tail))
                 (member (or head tail) '("arrow" "triangle" "triangle_outline"))
                 (stringp label) (listp data)
                 (not (excali--get text 'locked))
                 (or (not text) (eq arrow (excali--container-of text)))
                 (cl-every (lambda (e) (or (eq e arrow) (eq e text))) excali--selection)
                 (or (not mark)
                     (and (consp (cdr mark)) (eql 1 (alist-get 'version (cdr mark)))
                          (stringp (alist-get 'token (cdr mark))))))
        (list :id (excali--get arrow 'id) :version (excali--get arrow 'version)
              :from (if head start end) :to (if head end start)
              :label label :token (alist-get 'token (cdr mark)))))))

(defun excali-board--redraw-connection (previous)
  "Render the updated connection, restoring PREVIOUS if drawing fails."
  (condition-case err
      (progn (excali--render) (excali--sync-views t))
    ((error quit)
     (excali--restore previous)
     (signal (car err) (cdr err)))))

(defun excali-board-update-connection (connection label token &optional reverse)
  "Change the selected CONNECTION in one drawing history step.
Keep the current label for nil LABEL.  With REVERSE, swap the arrowheads
without moving the path or bindings.  A nil TOKEN demotes the arrow to a
plain drawing.  Return a board-local revision for guarded undo."
  (unless (and connection (equal connection (excali-board-connection))
               (or (null label) (and (stringp label) (not (string-empty-p label))))
               (or (null token) (and (stringp token) (not (string-empty-p token))))
               (not excali--history-hold) (> excali-history-limit 1))
    (user-error "Connection changed or board history unavailable"))
  ;; A programmatically created board may not have opened a Canvas view.
  ;; Establish its initial undo point without resetting existing history.
  (unless excali--frozen (excali--history-reset))
  (let* ((arrow (excali--element-by-id (plist-get connection :id)))
         (data (copy-tree (excali--get arrow 'customData) t))
         (before (excali--snapshot)))
    (unless (excali--same-scene-p before (car excali--undo-stack))
      (user-error "Finish the current board edit first"))
    (condition-case err
        (progn
          (setf (alist-get 'excaliRelation data nil 'remove)
                (and token `((version . 1) (token . ,token))))
          (excali--put arrow 'customData (or data :null))
          (when reverse
            (let ((head (excali--get arrow 'endArrowhead)))
              (excali--put arrow 'endArrowhead (or (excali--get arrow 'startArrowhead) :null))
              (excali--put arrow 'startArrowhead (or head :null))))
          (excali--touch arrow)
          (when (and label (not (equal label (plist-get connection :label))))
            (excali--set-text (or (excali--bound-text-of arrow)
                                  (excali--add-bound-text arrow)) label))
          (excali--sync-indices-maybe))
      ((error quit)
       (excali--restore before)
       (signal (car err) (cdr err))))
    (excali-board--redraw-connection before)
    (excali--commit)
    (car excali--undo-stack)))

(defun excali-board-connection-current-p (revision)
  "Return non-nil if REVISION is still the last undoable scene change."
  (and revision (eq revision (car excali--undo-stack))
       (not excali--history-hold) (cdr excali--undo-stack)
       (excali--same-scene-p revision (excali--snapshot))))

(defun excali-board-undo-connection (revision)
  "Undo only REVISION returned by `excali-board-update-connection'.
Never discard a subsequent board change or call a provider."
  (unless (excali-board-connection-current-p revision)
    (user-error "Board changed since the connection edit"))
  (excali--restore (cadr excali--undo-stack))
  (excali-board--redraw-connection revision)
  (push (pop excali--undo-stack) excali--redo-stack))

;;;###autoload
(defun excali-board-reverse-connection ()
  "Reverse a plain arrow between two reference cards without editing data."
  (interactive)
  (let ((edge (excali-board-connection)))
    (unless (and edge (not (plist-get edge :token)))
      (user-error "Select a plain directed arrow between reference cards"))
    (excali-board-update-connection edge nil nil t)))

(defun excali-board--provider (ref command)
  "Look up REF's explicitly enabled COMMAND, or fail closed."
  (let ((provider (cdr (assoc (alist-get 'provider ref) excali-board--providers))))
    (or (plist-get provider command)
        (and (eq command :edit) (plist-get provider :visit))
        (user-error "Board provider unavailable for %s" command))))

(defun excali-board--object-call (ref command)
  "Dispatch COMMAND on REF in this board."
  (funcall (excali-board--provider ref command) ref))

(defun excali-board-set-provider (name callbacks)
  "Enable NAME with CALLBACKS on this board only, or forget it with nil.
:resolve receives unique references and returns an alist of reference to
preview plist (:title STRING :lines STRINGS).  Omit missing references.
:visit and optional :edit take one reference.  No callback runs at redisplay."
  (unless (derived-mode-p 'excali-board-mode) (user-error "Not a board"))
  (unless (and (stringp name)
               (or (null callbacks)
                   (and (functionp (plist-get callbacks :resolve))
                        (functionp (plist-get callbacks :visit)))))
    (user-error "Invalid board provider"))
  (setq excali-board--providers (assoc-delete-all name excali-board--providers))
  (when callbacks (push (cons name callbacks) excali-board--providers))
  (excali-board-refresh-objects name))

(defun excali-board--format-preview (preview)
  "Convert plain PREVIEW lines to escaped native blocks once."
  (let ((heading t))
    (list :title (plist-get preview :title)
          :blocks
          (vconcat
           (cl-loop for line in (plist-get preview :lines)
                    for text = (string-replace
                                ">" "&gt;" (string-replace
                                            "<" "&lt;" (string-replace "&" "&amp;" line)))
                    collect (vector (if heading
                                        (format "<span size=\"x-large\"><b>%s</b></span>" text)
                                      text)
                                    0 [])
                    do (setq heading nil))))))

(defun excali-board--resolve-objects (name refs)
  "Refresh REFS for NAME without touching scene elements."
  (unless excali-board--previews
    (setq excali-board--previews (make-hash-table :test #'equal)))
  (let ((resolve (plist-get (cdr (assoc name excali-board--providers)) :resolve)))
    (dolist (ref refs) (remhash ref excali-board--previews))
    (when (and resolve refs)
      (pcase-dolist (`(,ref . ,preview) (funcall resolve refs))
        (when (and (equal name (alist-get 'provider ref)) (plist-get preview :lines))
          (puthash ref (excali-board--format-preview preview) excali-board--previews))))))

;;;###autoload
(defun excali-board-refresh-objects (&optional name)
  "Refresh attached data sources, optionally only provider NAME."
  (interactive)
  (unless (derived-mode-p 'excali-board-mode) (user-error "Not a board"))
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (el excali--elements)
      (when-let* (((not (excali--get el 'isDeleted)))
                  (ref (excali-board--object el))
                  (key (alist-get 'provider ref))
                  ((or (not name) (equal key name))))
        (push ref (gethash key groups))))
    ;; Discard stale entries even for cards hidden by undo or deletion.
    (when excali-board--previews
      (maphash (lambda (ref _)
                 (when (or (not name) (equal name (alist-get 'provider ref)))
                   (remhash ref excali-board--previews)))
               excali-board--previews))
    (unwind-protect
        (maphash (lambda (key refs)
                   (excali-board--resolve-objects key (delete-dups refs)))
                 groups)
      (unless (zerop (hash-table-count groups))
        (excali--render)
        (excali--sync-views t)))))

(defun excali-board--object-place ()
  "Find space for one new card without moving any existing shape."
  (let ((boxes (cl-loop for el in (excali--live-elements)
                        unless (member (excali--get el 'type) '("arrow" "line"))
                        collect (append (excali--aabb-for-element el) nil))))
    (cl-loop for i from 0
             ;; Leave room for a short label on hand-drawn connections.
             for px = (+ 52 (* 420 (% i 3)))
             for py = (+ 52 (* 252 (floor i 3)))
             unless (cl-loop for (a b c d) in boxes
                             thereis (and (< a (+ px 322)) (< (- px 22) c)
                                          (< b (+ py 184)) (< (- py 22) d)))
             return (cons px py))))

(defun excali-board-insert-object (ref)
  "Add an independently positioned occurrence of REF to the current board."
  (unless (derived-mode-p 'excali-board-mode) (user-error "Not a board"))
  (excali-board--resolve-objects (alist-get 'provider ref) (list ref))
  (unless (gethash ref excali-board--previews)
    (user-error "Object missing, ambiguous or outside this workspace"))
  (let* ((at (excali-board--object-place))
         (block (equal (alist-get 'scope ref) "block"))
         (card (excali--make-element
                "rectangle" (car at) (cdr at) '(width . 300.0) '(height . 162.0)
                (cons 'backgroundColor (if block "#e8f3ff" "#e8f7ef"))
                (cons 'strokeColor (if block "#306b9a" "#24785e"))
                '(fillStyle . "solid") '(roughness . 0) '(strokeWidth . 2)
                '(roundness . ((type . 3) (value . 12)))
                (list 'customData (cons 'excaliObject (copy-tree ref))))))
    (setq excali--elements (append excali--elements (list card)))
    (excali--select (list card))
    (excali--commit)
    (excali--render)
    (excali--sync-views)
    (excali--get card 'id)))

(provide 'excali-board-object)
;;; excali-board-object.el ends here
