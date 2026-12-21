(asdf:defsystem "clexdraw/core"
  :description "Display-independent Clexdraw document support"
  :depends-on ("cluim/core" "yason" "cl-base64")
  :pathname "src/"
  :components ((:file "core-package")
               (:file "document")
               (:file "geometry")
               (:file "binding")
               (:file "editing")
               (:file "flowchart")
               (:file "history")))

(asdf:defsystem "clexdraw"
  :description "A CLUIM desktop application for Excalidraw drawings"
  :depends-on ("clexdraw/core" "cluim" "cluim/editor" "cl-jpeg")
  :pathname "src/"
  :components ((:file "package")
               (:file "rough")
               (:file "render")
               (:file "canvas")
               (:file "text-editing")
               (:file "export")
               (:file "frame")
               (:file "start"))
  :in-order-to ((test-op (test-op "clexdraw/tests"))))

(asdf:defsystem "clexdraw/tests"
  :description "Display-independent Clexdraw tests"
  :depends-on ("clexdraw")
  :pathname "tests/"
  :components ((:file "tests")
               (:file "editing-tests")
               (:file "editor-ui-tests"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call :clexdraw.tests :run-tests)))

(asdf:defsystem "clexdraw/native-tests"
  :description "Native CLUIM and Barium integration tests for Clexdraw"
  :depends-on ("clexdraw")
  :pathname "tests/"
  :components ((:file "native-tests"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call :clexdraw.native-tests :run-tests)))
