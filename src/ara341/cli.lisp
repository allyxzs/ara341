;;;; cli.lisp — interface de linha de comando do ARA 341.
;;;;
;;;; Comandos:
;;;;   ara341 --version                  mostra a versão
;;;;   ara341 demo                       demonstração completa
;;;;   ara341 automato <palavra>         DFA "termina em ab"
;;;;   ara341 regex <padrao> <palavra>   expressão regular de Thompson
;;;;   ara341 turing <maquina> [entrada] máquina de Turing
;;;;   ara341 lambda <expressao>         cálculo lambda
;;;;   ara341 serve [--port 3410]        servidor web em 127.0.0.1
;;;;
;;;; Uso inválido imprime a ajuda em pt-BR e sai com código 1.

(in-package #:ara341)

(defparameter *versao* "ARA 341 1.0.0")

(defun mostrar-ajuda (&optional (fluxo *standard-output*))
  (format fluxo "ARA 341 — Teoria da Computação em Common Lisp~%")
  (format fluxo "\"O que pode ser computado?\"~%~%")
  (format fluxo "Uso:~%")
  (format fluxo "  ara341 --version                  mostra a versão~%")
  (format fluxo "  ara341 demo                       demonstração completa~%")
  (format fluxo "  ara341 automato <palavra>         DFA que aceita palavras terminadas em ab~%")
  (format fluxo "  ara341 regex <padrao> <palavra>   testa uma expressão regular~%")
  (format fluxo "  ara341 turing <maquina> [entrada] executa uma máquina de Turing~%")
  (format fluxo "  ara341 lambda <expressao>         reduz um termo lambda~%")
  (format fluxo "  ara341 serve [--port 3410]        servidor web em 127.0.0.1~%~%")
  (format fluxo "Máquinas de Turing disponíveis: ~{~a~^, ~}~%"
          (nomes-maquinas-turing))
  (format fluxo "No cálculo lambda, soma, mult, fatorial e Y já vêm definidos;~%")
  (format fluxo "números são numerais de Church. Ex.: ara341 lambda \"fatorial 4\"~%"))

(defun erro-uso (mensagem)
  "Mensagem de erro em pt-BR, ajuda e código de saída 1."
  (format *error-output* "Erro: ~a~%~%" mensagem)
  (mostrar-ajuda *error-output*)
  1)

(defun comando-automato (argumentos)
  (if (/= (length argumentos) 1)
      (erro-uso "o comando automato espera exatamente uma palavra.")
      (let ((palavra (first argumentos)))
        (if (notevery (lambda (c) (member c '(#\a #\b))) palavra)
            (erro-uso "a palavra só pode conter os símbolos a e b.")
            (multiple-value-bind (final caminho)
                (dfa-simular *dfa-termina-em-ab* palavra)
              (declare (ignore final))
              (format t "Palavra: \"~a\"~%" palavra)
              (format t "Caminho: ~{~a~^ -> ~}~%" caminho)
              (format t "Resultado: ~a~%"
                      (if (dfa-aceita-p *dfa-termina-em-ab* palavra)
                          "aceita (termina em ab)"
                          "rejeita (não termina em ab)"))
              0)))))

(defun comando-regex (argumentos)
  (if (/= (length argumentos) 2)
      (erro-uso "o comando regex espera um padrão e uma palavra.")
      (destructuring-bind (padrao palavra) argumentos
        (handler-case
            (progn
              (format t "Padrão: ~a~%" padrao)
              (format t "Palavra: \"~a\"~%" palavra)
              (format t "Resultado: ~a~%"
                      (if (regex-aceita-p padrao palavra)
                          "casa com o padrão"
                          "não casa com o padrão"))
              0)
          (error (condicao)
            (erro-uso (format nil "~a" condicao)))))))

(defun comando-turing (argumentos)
  (cond
    ((or (null argumentos) (> (length argumentos) 2))
     (erro-uso "o comando turing espera uma máquina e, opcionalmente, uma entrada."))
    ((null (maquina-turing-por-nome (first argumentos)))
     (erro-uso (format nil "máquina desconhecida: ~a. Disponíveis: ~{~a~^, ~}."
                       (first argumentos) (nomes-maquinas-turing))))
    (t
     (let* ((nome (first argumentos))
            (entrada (or (second argumentos) ""))
            (resultado (executar-turing (maquina-turing-por-nome nome)
                                        entrada)))
       (format t "Máquina: ~a~%" nome)
       (format t "Entrada: \"~a\"~%" entrada)
       (format t "Status: ~a~%"
               (string-downcase (symbol-name (getf resultado :status))))
       (format t "Passos: ~d~%" (getf resultado :passos))
       (format t "Fita: \"~a\"~%" (getf resultado :fita))
       (format t "Uns na fita: ~d~%" (getf resultado :uns))
       0))))

(defun comando-lambda (argumentos)
  (if (/= (length argumentos) 1)
      (erro-uso "o comando lambda espera exatamente uma expressão (entre aspas).")
      (handler-case
          (multiple-value-bind (resultado passos terminou)
              (normalizar (expandir-ambiente
                           (lambda-analisar (first argumentos))))
            (format t "Expressão: ~a~%" (first argumentos))
            (format t "Forma normal: ~a~%" (lambda-imprimir resultado))
            (format t "Passos beta: ~d~%" passos)
            (let ((numero (and terminou (church-numero resultado))))
              (when numero
                (format t "Como número de Church: ~d~%" numero)))
            (unless terminou
              (format t "Aviso: limite de passos atingido; o termo pode não ter forma normal.~%"))
            0)
        (error (condicao)
          (erro-uso (format nil "~a" condicao))))))

(defun comando-serve (argumentos)
  (let ((porta 3410))
    (loop while argumentos
          do (let ((argumento (pop argumentos)))
               (cond
                 ((string= argumento "--port")
                  (let ((valor (pop argumentos)))
                    (unless (and valor
                                 (every #'digit-char-p valor)
                                 (plusp (length valor)))
                      (return-from comando-serve
                        (erro-uso "--port espera um número de porta.")))
                    (setf porta (parse-integer valor))))
                 (t
                  (return-from comando-serve
                    (erro-uso (format nil "opção desconhecida para serve: ~a"
                                      argumento)))))))
    (servir :porta porta)
    0))

(defun main ()
  "Ponto de entrada da CLI. Devolve o código de saída do processo."
  (let ((argumentos (uiop:command-line-arguments)))
    (cond
      ((null argumentos)
       (erro-uso "nenhum comando informado."))
      ((member (first argumentos) '("--version" "-v" "versao")
               :test #'string=)
       (format t "~a~%" *versao*)
       0)
      ((member (first argumentos) '("--help" "-h" "ajuda") :test #'string=)
       (mostrar-ajuda)
       0)
      ((string= (first argumentos) "demo")
       (write-string (demo-texto))
       0)
      ((string= (first argumentos) "automato")
       (comando-automato (rest argumentos)))
      ((string= (first argumentos) "regex")
       (comando-regex (rest argumentos)))
      ((string= (first argumentos) "turing")
       (comando-turing (rest argumentos)))
      ((string= (first argumentos) "lambda")
       (comando-lambda (rest argumentos)))
      ((string= (first argumentos) "serve")
       (comando-serve (rest argumentos)))
      (t
       (erro-uso (format nil "comando desconhecido: ~a"
                         (first argumentos)))))))
