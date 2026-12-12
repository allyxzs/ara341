;; Linguagem principal: Common Lisp.
;;;; main.lisp — ponto de entrada do ARA 341.
;;;;
;;;; Carrega os módulos (src/carregar.lisp) e despacha para a CLI
;;;; (src/ara341/cli.lisp), saindo com o código devolvido por ela.
;;;; Executado pelo lançador bin/ara341 via `sbcl --script`.

(let ((carregador (merge-pathnames
                   "carregar.lisp"
                   (make-pathname :directory
                                  (pathname-directory *load-truename*)))))
  (load carregador :external-format :utf-8))

(handler-case
    (uiop:quit (ara341:main))
  (error (condicao)
    (format *error-output* "Erro: ~a~%" condicao)
    (uiop:quit 1)))
