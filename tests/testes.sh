#!/bin/sh
# Verificações de integração do ARA 363 (o núcleo numérico é
# testado dentro do COBOL, via `./bin/ara363 test`).
set -eu
DIR=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$DIR"
falhas=0
total=0
confere() {
  total=$((total + 1))
  if [ "$2" != "$3" ]; then
    echo "FALHOU: $1 (obtido=$2 esperado=$3)"
    falhas=$((falhas + 1))
  fi
}
confere "versão" "$(./bin/ara363 --version)" "ARA 363 1.0.0"
confere "api-beta média" \
  "$(./bin/ara363 api-beta 2 2 7 3 | grep -o '"media":[0-9.]*')" \
  '"media":0.642857'
confere "api-medico vpp" \
  "$(./bin/ara363 api-medico 0.99 0.95 0.01 | grep -o '"vpp":[0-9.]*')" \
  '"vpp":0.166667'
confere "api-fator bf10" \
  "$(./bin/ara363 api-fator 9 1 | grep -o '"bf10":[0-9.]*')" \
  '"bf10":9.309091'
confere "grafico é o gerador COBOL" \
  "$(./bin/ara363 grafico | md5sum | cut -d' ' -f1)" \
  "$(md5sum assets/grafico.svg | cut -d' ' -f1)"
confere "grafico tem carimbo" \
  "$(grep -c ARQUIVADO assets/grafico.svg)" "1"
confere "página tem formulário" \
  "$(./bin/ara363 pagina | grep -c '<form')" "3"
confere "página menciona ARA 363" \
  "$(./bin/ara363 pagina | grep -c 'ARA 363')" "3"
echo "$((total - falhas))/$total testes de integração passaram"
[ "$falhas" -eq 0 ]
