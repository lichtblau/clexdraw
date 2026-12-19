(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(clexdraw.bootstrap:load-clexdraw "clexdraw/tests")
(asdf:test-system "clexdraw")
