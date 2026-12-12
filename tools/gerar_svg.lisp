;;;; gerar_svg.lisp — regenera assets/grafico.svg a partir do código.
;;;;
;;;; O diagrama é montado à mão em src/ara341/svg.lisp (determinístico
;;;; byte a byte). Rode com `sbcl --script tools/gerar_svg.lisp`; o CI
;;;; regenera e confere com `git diff --exit-code assets/grafico.svg`.

(require :asdf)

(defparameter *raiz*
  (make-pathname :directory (butlast (pathname-directory *load-truename*))))

(load (merge-pathnames "src/carregar.lisp" *raiz*) :external-format :utf-8)

(let ((destino (merge-pathnames "assets/grafico.svg" *raiz*)))
  (with-open-file (saida destino
                         :direction :output
                         :if-exists :supersede
                         :external-format :utf-8)
    (write-string (ara341:gerar-grafico-svg) saida))
  (format t "assets/grafico.svg regenerado.~%"))
