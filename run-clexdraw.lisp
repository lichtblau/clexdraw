(load (merge-pathnames "scripts/bootstrap.lisp" *load-truename*))
(clexdraw.bootstrap:load-clexdraw)
(clexdraw:start :pathname (first (uiop:command-line-arguments)))
