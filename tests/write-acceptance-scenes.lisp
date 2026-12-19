(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(clexdraw.bootstrap:load-clexdraw "clexdraw/core")

(let* ((directory (uiop:ensure-directory-pathname
                   (or (uiop:getenv "CLEXDRAW_ACCEPTANCE_DIR")
                       "/tmp/clexdraw-acceptance/")))
       (created-path (merge-pathnames "created.excalidraw" directory))
       (edited-a-path (merge-pathnames "edited-a.excalidraw" directory))
       (edited-b-path (merge-pathnames "edited-b.excalidraw" directory)))
  (ensure-directories-exist directory)
  (let ((document (clexdraw.core:make-blank-document))
        (source-id nil) (target-id nil) (arrow-id nil))
    (multiple-value-bind (next id)
        (clexdraw.core:create-shape document "rectangle" 40 40 180 100
                                    :style '(("backgroundColor" . "#e7f5ff")))
      (setf document next source-id id))
    (multiple-value-bind (next id)
        (clexdraw.core:set-element-label document source-id "Process")
      (declare (ignore id))
      (setf document next))
    (multiple-value-bind (next id)
        (clexdraw.core:create-shape document "diamond" 360 40 160 100
                                    :style '(("backgroundColor" . "#e6fcf5")))
      (setf document next target-id id))
    (multiple-value-bind (next id)
        (clexdraw.core:set-element-label document target-id "Done")
      (declare (ignore id))
      (setf document next))
    (multiple-value-bind (next id)
        (clexdraw.core:create-linear document "arrow" 220 90 360 90
                                     :start-target-id source-id :end-target-id target-id)
      (setf document next arrow-id id))
    (multiple-value-bind (next id)
        (clexdraw.core:set-element-label document arrow-id "next")
      (declare (ignore id))
      (setf document next))
    (clexdraw.core:write-document document created-path))
  (let* ((fixture (merge-pathnames "tests/fixtures/03-text-connectors.excalidraw"
                                   (asdf:system-source-directory "clexdraw")))
         (document (clexdraw.core:read-document fixture))
         (history (clexdraw.core:make-document-history document)))
    (clexdraw.core:history-commit
     history (clexdraw.core:move-elements document '("connector-source") 40 30))
    (assert (= 40 (clexdraw.core:element-x
                   (clexdraw.core:document-element
                    (clexdraw.core:history-undo history) "connector-source"))))
    (assert (= 80 (clexdraw.core:element-x
                   (clexdraw.core:document-element
                    (clexdraw.core:history-redo history) "connector-source"))))
    (clexdraw.core:history-commit
     history (clexdraw.core:restyle-elements
              (clexdraw.core:history-document history) '("connector-source")
              '(("strokeColor" . "#e03131") ("fillStyle" . "cross-hatch"))))
    (clexdraw.core:write-document (clexdraw.core:history-document history) edited-a-path)
    (clexdraw.core:write-document (clexdraw.core:history-document history) edited-b-path))
  (format t "~&~A~%~A~%~A~%" created-path edited-a-path edited-b-path))
