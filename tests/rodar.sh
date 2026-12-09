#!/bin/sh
# Roda um executavel de teste com os dados e o temp do instalador numa pasta
# propria e descartavel (RALINSTALADOR_DADOS), nunca na pasta real do instalador.
# Uso: tests/rodar.sh <executavel> [argumentos...]
D=$(mktemp -d /tmp/ralinst-testes.XXXXXX) || exit 1
RALINSTALADOR_DADOS=$D "$@"
R=$?
rm -rf "$D"
exit $R
