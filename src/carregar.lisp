;;;; carregar.lisp — carrega todos os módulos do ARA 341, em ordem.
;;;;
;;;; Usado pela CLI (src/main.lisp), pelos testes e pelas ferramentas.
;;;; Os caminhos são resolvidos a partir da localização deste arquivo,
;;;; então o projeto funciona de qualquer diretório de trabalho.

(require :asdf)

(let ((diretorio (make-pathname
                  :directory (append (pathname-directory *load-truename*)
                                     (list "ara341")))))
  (dolist (modulo '("pacote" "automatos" "regex" "gramatica" "turing"
                    "lambda" "json" "svg" "demo" "web" "cli"))
    (load (merge-pathnames (format nil "~a.lisp" modulo) diretorio)
          :external-format :utf-8)))
