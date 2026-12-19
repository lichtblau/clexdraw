(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(clexdraw.bootstrap:load-clexdraw "clexdraw/native-tests")
(asdf:test-system "clexdraw/native-tests")
