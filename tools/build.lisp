;;;; build.lisp — compila todos os módulos do ARA 341 para build/*.fasl.
;;;;
;;;; O `make build` serve como verificação de compilação: se qualquer
;;;; módulo falhar ao compilar, o processo sai com código 1. Em tempo de
;;;; execução, o lançador bin/ara341 carrega as fontes diretamente.

(require :asdf)

(let* ((raiz (make-pathname
              :directory (butlast (pathname-directory *load-truename*))))
       (modulos '("pacote" "automatos" "regex" "gramatica" "turing"
                  "lambda" "json" "svg" "demo" "web" "cli"))
       (falhas 0))
  ;; Carrega tudo primeiro para o compilador conhecer as definições
  ;; cruzadas entre módulos (sem avisos de função indefinida).
  (load (merge-pathnames "src/carregar.lisp" raiz) :external-format :utf-8)
  (ensure-directories-exist (merge-pathnames "build/" raiz))
  (dolist (modulo modulos)
    (let ((fonte (merge-pathnames (format nil "src/ara341/~a.lisp" modulo)
                                  raiz))
          (saida (merge-pathnames (format nil "build/~a.fasl" modulo) raiz)))
      (multiple-value-bind (arquivo avisos falha)
          (compile-file fonte :output-file saida :external-format :utf-8)
        (declare (ignore arquivo avisos))
        (when falha
          (incf falhas)
          (format *error-output* "Erro ao compilar ~a~%" modulo)))))
  (if (zerop falhas)
      (format t "Build OK: ~d módulos compilados para build/.~%"
              (length modulos))
      (format *error-output* "Build falhou em ~d módulo(s).~%" falhas))
  (uiop:quit (if (zerop falhas) 0 1)))
