;;;; json.lisp — construção de JSON à mão, sem biblioteca externa.
;;;;
;;;; Cada função devolve um trecho de JSON já renderizado como texto;
;;;; json-objeto monta o objeto final a partir de pares (chave . trecho).

(in-package #:ara341)

(defun json-escapar (texto)
  "Escapa um texto para caber entre aspas num documento JSON."
  (with-output-to-string (saida)
    (loop for caractere across texto
          do (case caractere
               (#\" (write-string "\\\"" saida))
               (#\\ (write-string "\\\\" saida))
               (#\Newline (write-string "\\n" saida))
               (#\Return (write-string "\\r" saida))
               (#\Tab (write-string "\\t" saida))
               (otherwise
                (if (< (char-code caractere) 32)
                    (format saida "\\u~4,'0x" (char-code caractere))
                    (write-char caractere saida)))))))

(defun json-texto (texto)
  "Um texto como valor JSON: \"...\" com escapes."
  (format nil "\"~a\"" (json-escapar texto)))

(defun json-numero (numero)
  "Um número inteiro como valor JSON."
  (format nil "~d" numero))

(defun json-booleano (valor)
  "true ou false, conforme VALOR."
  (if valor "true" "false"))

(defun json-lista-textos (textos)
  "Uma lista de textos como array JSON de strings."
  (format nil "[~{~a~^, ~}]" (mapcar #'json-texto textos)))

(defun json-objeto (pares)
  "Monta um objeto JSON a partir de pares (chave . valor-renderizado)."
  (format nil "{~{~a~^, ~}}"
          (mapcar (lambda (par)
                    (format nil "~a: ~a" (json-texto (car par)) (cdr par)))
                  pares)))
