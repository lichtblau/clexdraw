(defpackage #:clexdraw.core
  (:use #:cl)
  (:export #:document #:document-pathname #:document-source #:document-root
           #:document-elements #:document-records #:document-element-map
           #:document-app-state #:document-files #:document-assets
           #:document-warnings #:document-background #:document-element
           #:read-document #:parse-document #:decode-scene-asset
           #:scene-error #:scene-error-pathname #:scene-error-message
           #:scene-element #:element-source #:element-id #:element-type
           #:element-ordinal #:element-property #:element-deleted-p
           #:element-supported-p #:element-x #:element-y #:element-width
           #:element-height #:element-angle #:element-points
           #:element-group-ids #:element-frame-id #:element-container-id
           #:element-bound-elements #:element-start-binding #:element-end-binding
           #:element-file-id #:scene-asset #:scene-asset-id
           #:scene-asset-mime-type #:scene-asset-data
           #:json-get #:json-null-p #:json-true-p #:json-false-p
           #:document-bounds #:element-bounds #:element-hit-test-p
           #:element-absolute-points #:rotate-point #:point-segment-distance
           #:binding-snap #:binding-snap-x #:binding-snap-y #:binding-snap-element
           #:binding-snap-kind #:binding-snap-midpoints #:snap-binding-point
           #:make-blank-document #:serialize-document #:write-document
           #:document-with-pathname #:expand-selection #:marquee-selection
           #:bound-label #:move-elements #:resize-element #:rotate-element
           #:elbow-element-p #:adjust-linear-endpoint #:adjust-linear-point #:insert-linear-point
           #:reverse-arrow #:set-element-label
           #:create-shape #:create-text #:create-linear #:create-freedraw
           #:build-flowchart #:flowchart-node-element-p
           #:restyle-elements #:delete-elements #:copy-elements #:paste-elements
           #:group-elements #:ungroup-elements #:reorder-elements
           #:document-history #:make-document-history #:history-document
           #:history-pathname #:history-dirty-p #:history-can-undo-p
           #:history-can-redo-p #:history-commit #:history-undo #:history-redo
           #:history-mark-saved))
