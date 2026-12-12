<p align="center">
  <img src="assets/logo.svg" alt="Logo do ARA 341" width="220">
</p>

<h1 align="center">ARA 341 — Teoria da Computação em Common Lisp</h1>

<p align="center"><em>"O que pode ser computado?"</em></p>

<p align="center">
  <img src="https://img.shields.io/badge/linguagem-Common%20Lisp-blue" alt="Common Lisp">
  <img src="https://img.shields.io/badge/vers%C3%A3o-1.0.0-green" alt="Versão 1.0.0">
  <img src="https://img.shields.io/badge/testes-155%2F155-brightgreen" alt="155/155 testes">
  <img src="https://img.shields.io/badge/licen%C3%A7a-MIT-yellow" alt="Licença MIT">
  <img src="https://github.com/allyxzs/ara341/actions/workflows/ci.yml/badge.svg" alt="CI">
</p>

O **ARA 341** é um agente de **teoria da computação** escrito em **Common Lisp**
puro (só a biblioteca padrão e o `sb-bsd-sockets` que acompanha o SBCL — zero
dependências externas, nada de Quicklisp). Ele percorre, passo a passo e com
código de verdade, os modelos clássicos que respondem à pergunta *"o que pode
ser computado?"*:

- **Autômatos finitos** — DFA, NFA com transições-ε, construção de
  subconjuntos, minimização de Moore e equivalência com palavra testemunha;
- **Expressões regulares** — parser próprio e construção de Thompson;
- **Gramáticas livres de contexto** — forma normal de Chomsky e algoritmo CYK;
- **Máquina de Turing** — simulador com fita infinita, busy beavers BB(2) e
  BB(3) e a demonstração diagonal do **problema da parada**;
- **Cálculo lambda** — alfa-conversão, substituição sem captura, redução beta
  em ordem normal, numerais de Church e fatorial via combinador **Y**;
- **Hierarquia de Chomsky** ligando todos os módulos.

Tudo em português, com CLI, servidor web local e uma suíte de **155 testes**
com harness próprio.

<p align="center">
  <img src="assets/demo.gif" alt="Demonstração do ARA 341 no terminal" width="820">
</p>

<p align="center">
  <img src="assets/print.png" alt="Saída do comando demo" width="820">
</p>

## Como rodar

Requer o **SBCL** (Steel Bank Common Lisp):

```sh
sudo apt install sbcl   # Debian/Ubuntu
git clone https://github.com/allyxzs/ara341.git
cd ara341
./bin/ara341 demo
```

Se o SBCL estiver em outro lugar, aponte a variável `SBCL` para ele:
`SBCL=/caminho/do/sbcl ./bin/ara341 demo`. O `make` também aceita
`make test SBCL=/caminho/do/sbcl`.

## Demonstração

`./bin/ara341 demo` produz exatamente isto (saída real, determinística):

```text
ARA 341 — Teoria da Computação em Common Lisp
"O que pode ser computado?"

== 1. Autômatos finitos ==
DFA "termina em ab" lendo "abab": q0 -> q1 -> q2 -> q1 -> q2 (aceita: sim)
DFA "termina em ab" lendo "aba": aceita: não
Minimização de Moore: paridade de a's, 4 estados -> 2 estados
DFA "termina em ab" ≡ regex (a|b)*ab? sim
DFA "termina em ab" ≡ regex (a|b)*ba? não; testemunha: "ab"

== 2. Expressões regulares (Thompson) ==
regex (a|b)*abb aceita "abb": sim; aceita "ab": não
DFA mínimo de (a|b)*abb: 4 estados
regex ab+c? aceita "abbb": sim; aceita "ac": não

== 3. Gramáticas livres de contexto (CYK) ==
a^n b^n aceita "aaabbb": sim; aceita "aaabb": não
palíndromos pares aceita "abba": sim; aceita "abab": não

== 4. Máquina de Turing ==
incremento binário: 1011 -> 1100 em 8 passos
palíndromo "abba": aceita em 23 passos
busy beaver BB(2): 6 passos, 4 uns (o máximo de 2 estados)
busy beaver BB(3): 6 uns em 13 passos (Σ(3) = 6, o máximo)
busy beaver lenta: 21 passos, 5 uns (S(3) = 21, o máximo)
máquina infinita com limite de 10 passos: status limite

== 5. O problema da parada ==
Suponha que exista um programa PARA?(programa, entrada) que sempre
responde, em tempo finito, se o programa para ou entra em loop.
Construímos então o programa paradoxal D:
  D(p): se PARA?(p, p) disser "para", entre em loop para sempre;
        se disser "loop", pare imediatamente.
Agora rode D sobre ele mesmo, D(D). Só há duas possibilidades:
  - se D(D) para, é porque PARA?(D, D) disse "loop" — contradição;
  - se D(D) entra em loop, é porque PARA?(D, D) disse "para" —
    contradição de novo.
Logo, PARA? não pode existir: a parada é indecidível. É por isso que
o simulador deste projeto usa um limite de passos em vez de prometer
uma resposta para qualquer máquina.

== 6. Cálculo lambda ==
(λx. λy. x) y -> λy1. y (sem captura: o y livre continua livre)
soma 2 3 = 5 (numerais de Church, 6 passos beta)
mult 3 4 = 12 (9 passos beta)
fatorial 4 = 24 (recursão via combinador Y, 3873 passos beta)

== 7. Hierarquia de Chomsky ==
regulares ⊂ livres de contexto ⊂ decidíveis ⊂ Turing-reconhecíveis
  palavras terminadas em ab: regular
  (a|b)*abb: regular
  a^n b^n (mesmo número de a's e b's): livre de contexto
  palíndromos pares: livre de contexto
  incremento binário (sempre para): decidível
  busy beaver de 3 estados (sempre para): decidível
  o problema da parada: indecidível
```

## Comandos da CLI

```sh
./bin/ara341 --version                  # ARA 341 1.0.0
./bin/ara341 demo                       # demonstração completa
./bin/ara341 automato <palavra>         # DFA que aceita palavras terminadas em ab
./bin/ara341 regex <padrao> <palavra>   # testa uma expressão regular
./bin/ara341 turing <maquina> [entrada] # executa uma máquina de Turing
./bin/ara341 lambda <expressao>         # reduz um termo lambda
./bin/ara341 serve [--port 3410]        # servidor web em 127.0.0.1
```

Exemplos reais:

```console
$ ./bin/ara341 automato abab
Palavra: "abab"
Caminho: q0 -> q1 -> q2 -> q1 -> q2
Resultado: aceita (termina em ab)

$ ./bin/ara341 regex '(a|b)*abb' aabb
Padrão: (a|b)*abb
Palavra: "aabb"
Resultado: casa com o padrão

$ ./bin/ara341 turing incremento 1011
Máquina: incremento
Entrada: "1011"
Status: aceita
Passos: 8
Fita: "1100"
Uns na fita: 2

$ ./bin/ara341 turing busy-beaver-3
Máquina: busy-beaver-3
Entrada: ""
Status: aceita
Passos: 13
Fita: "111111"
Uns na fita: 6

$ ./bin/ara341 lambda "fatorial 4"
Expressão: fatorial 4
Forma normal: λf. λx. f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f (f x)))))))))))))))))))))))
Passos beta: 3873
Como número de Church: 24
```

Máquinas de Turing disponíveis: `incremento`, `palindromo`, `busy-beaver-2`,
`busy-beaver-3`, `busy-beaver-3-lenta` e `infinita`. No cálculo lambda,
`soma`, `mult`, `pred`, `iszero`, `verdadeiro`, `falso`, `Y` e `fatorial` já
vêm definidos, e números são numerais de Church. Uso inválido mostra a ajuda
em pt-BR e sai com código 1.

## Servidor web e API

`./bin/ara341 serve` sobe um servidor HTTP próprio escutando **somente em
`127.0.0.1:3410`**:

| Rota | Descrição |
| --- | --- |
| `GET /` | página inicial em pt-BR |
| `GET /api/automato?palavra=abab` | DFA "termina em ab": aceitação e caminho |
| `GET /api/regex?padrao=...&palavra=...` | a palavra casa com o padrão? |
| `GET /api/turing?maquina=...&entrada=...` | executa a máquina (entrada opcional) |
| `GET /api/lambda?expressao=...` | forma normal, passos beta e número de Church |
| `GET /api/grafico.svg` | diagrama de estados do DFA |

Contrato: parâmetro ausente ou inválido → **400**; rota desconhecida →
**404**; método diferente de GET → **405**. O JSON é montado à mão, com
`charset=utf-8` em todas as respostas.

Exemplo real:

```console
$ curl "http://127.0.0.1:3410/api/automato?palavra=abab"
{"palavra": "abab", "aceita": true, "caminho": ["q0", "q1", "q2", "q1", "q2"]}
```

<p align="center">
  <img src="assets/grafico.svg" alt="Diagrama de estados do DFA que aceita palavras terminadas em ab" width="760">
</p>

## A teoria, passo a passo

### 1. Autômatos finitos

Um **DFA** lê a palavra símbolo a símbolo, sempre sabendo exatamente em que
estado está. O DFA do projeto aceita as palavras sobre `{a, b}` terminadas em
`ab`: `q0` (nada útil lido), `q1` (último símbolo foi `a`) e `q2` (terminou
em `ab`, estado final). Um **NFA** pode estar em vários estados ao mesmo
tempo e mudar de estado sem consumir símbolo (transições-ε); a palavra é
aceita se *existe* um caminho que termina num estado final. A **construção de
subconjuntos** transforma qualquer NFA num DFA equivalente — cada estado do
DFA é o conjunto de estados em que o NFA pode estar. A **minimização de
Moore** refina uma partição de estados até sobrar só o essencial: o DFA de
paridade de `a`'s do projeto tem 4 estados redundantes e minimiza para 2. E
dois DFAs são **equivalentes** quando o produto cartesiano dos estados nunca
mistura final com não final; quando diferem, o projeto devolve uma palavra
**testemunha** da diferença.

### 2. Expressões regulares (Thompson)

O parser aceita concatenação, alternância `|`, estrela `*`, uma-ou-mais `+`,
opcional `?`, parênteses e escapes com `\`. A **construção de Thompson**
monta um NFA ligando fragmentos com transições-ε; depois, subconjuntos +
Moore produzem o DFA mínimo — o mesmo caminho de um motor de regex sério.
O padrão `(a|b)*abb`, por exemplo, compila para um DFA mínimo de 4 estados, e
o casamento é sempre da palavra **inteira**.

### 3. Gramáticas livres de contexto (CYK)

Autômatos finitos não contam: `{ a^n b^n }` exige lembrar quantos `a`'s
vieram. Gramáticas livres de contexto resolvem isso. Na **forma normal de
Chomsky** (produções `A -> B C` ou `A -> a`), o algoritmo **CYK** decide a
pertinência em tempo cúbico, preenchendo uma tabela de trechos da palavra por
programação dinâmica. O projeto traz `a^n b^n` e os palíndromos pares
(`aa`, `abba`, `baab`, ...).

### 4. Máquina de Turing e o problema da parada

Fita infinita nos dois sentidos, cabeça que lê, escreve e anda uma casa, e um
conjunto finito de estados: é o modelo de computação mais poderoso que
conhecemos. As máquinas embutidas somam 1 a um binário (`1011 -> 1100` em 8
passos), reconhecem palíndromos marcando as pontas, e incluem os **busy
beavers**: BB(2) para em 6 passos deixando 4 uns; BB(3) deixa **6 uns** em 13
passos (Σ(3) = 6, o máximo para 3 estados) e sua irmã lenta demora **21
passos** (S(3) = 21, também o máximo). Convenções: um passo é uma transição
executada, incluindo a que entra no estado de parada; o branco vale 0 nas
máquinas busy beaver. Como nem toda máquina para — e nenhum programa decide a
parada em geral, como mostra o argumento diagonal de Turing incluído no demo —
o simulador usa um **limite de passos**.

### 5. Cálculo lambda

Só variáveis, abstração (`λx. corpo`) e aplicação — e mesmo assim computa
tudo que a máquina de Turing computa. O módulo implementa parser (aceita `λ`
ou `\`), **alfa-conversão**, **substituição sem captura** (`(λx. λy. x) y`
reduz para `λy1. y`, nunca `λy. y`) e **redução beta em ordem normal**, a
estratégia que encontra a forma normal sempre que ela existe. Com numerais de
Church, `soma 2 3 = 5` e `mult 3 4 = 12`; com o combinador de ponto fixo
**Y**, `fatorial 4 = 24` em 3873 passos beta — recursão sem nenhuma primitiva
de recursão.

### 6. Hierarquia de Chomsky

```
regulares ⊂ livres de contexto ⊂ decidíveis ⊂ Turing-reconhecíveis
```

Cada módulo mora num andar: autômatos e regex nas regulares; gramáticas nas
livres de contexto; incremento e busy beavers nas decidíveis (sempre param);
e o problema da parada além de todos eles — indecidível.

## Estrutura do projeto

```
ara341/
├── bin/ara341                  # lançador (usa ${SBCL:-sbcl})
├── src/
│   ├── main.lisp               # ponto de entrada
│   ├── carregar.lisp           # carrega os módulos em ordem
│   └── ara341/
│       ├── pacote.lisp         # definição do pacote
│       ├── automatos.lisp      # DFA, NFA, subconjuntos, Moore, equivalência
│       ├── regex.lisp          # parser + construção de Thompson
│       ├── gramatica.lisp      # forma normal de Chomsky + CYK
│       ├── turing.lisp         # máquina de Turing, busy beavers, parada
│       ├── lambda.lisp         # cálculo lambda e numerais de Church
│       ├── json.lisp           # JSON montado à mão
│       ├── svg.lisp            # diagrama de estados gerado à mão
│       ├── demo.lisp           # hierarquia de Chomsky + demonstração
│       ├── web.lisp            # servidor HTTP em 127.0.0.1 (sb-bsd-sockets)
│       └── cli.lisp            # interface de linha de comando
├── tests/test_ara341.lisp      # 155 testes, harness próprio
├── tools/
│   ├── build.lisp              # compila os módulos para build/
│   ├── gerar_svg.lisp          # regenera assets/grafico.svg
│   └── make_gifs.py            # gera demo.gif e print.png (PIL)
├── assets/                     # logo.svg, grafico.svg, demo.gif, print.png
├── Makefile                    # build, test, demo, serve, clean
└── .github/workflows/ci.yml    # CI: testes, build, demo e gráfico
```

## Testes

```sh
make test    # 155/155 testes passaram
make build   # compila os 11 módulos para build/*.fasl
```

Os testes cobrem os valores clássicos: minimização 4 → 2 estados, DFA mínimo
de `(a|b)*abb` com 4 estados, CYK aceitando `aaabbb` e rejeitando `aaabb`,
BB(2) com 6 passos e 4 uns, BB(3) com 6 uns e a lenta com 21 passos,
`fatorial 4 = 24` via Y, substituição sem captura, o contrato do JSON e a
comparação byte a byte de `assets/grafico.svg` com o gerador (o CI regenera o
arquivo e confere com `git diff --exit-code`).

## Licença e créditos

Licença [MIT](LICENSE). Feito por **allyxzs**, como parte da família **ARA** de
agentes matemáticos especializados — um domínio e uma linguagem novos a cada
número.
