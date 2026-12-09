#!/bin/sh
# Regressao: um pacote que fica de fora da rodada (dependencia nao baixada)
# tambem sai da lista da IDE, para o lazbuild --build-ide nao abortar com
# "Unable to open the package" por um pacote do RAL antigo. Offline de proposito
# (unshare -rn): o download do mORMot2 falha e o SynopseRAL fica de fora.
# Uso: tests/dependencia_fora.sh <raiz de um Lazarus de teste com SynopseRAL na lista> <RAL 2.0>
#   (use uma COPIA da IDE: o teste altera a configuracao dela)
IDE=$1; RAL=$2
D=$(mktemp -d /tmp/ralinst-testes.XXXXXX) || exit 1
RALINSTALADOR_DADOS=$D unshare -rn "$(dirname "$0")/../cli/ralcli" instalar --ide="$IDE" \
  --local="$RAL" --pasta="$D/base" --pacotes=PascalRAL,SynopseRAL --sem-reconstruir --sim \
  > "$D/saida.txt" 2>&1
if grep -q "sai da IDE: SynopseRAL" "$D/saida.txt" && ! grep -q "Unable to open" "$D/saida.txt"; then
  echo "ok: SynopseRAL saiu da lista da IDE"; R=0
else
  echo "FALHA: SynopseRAL continuou na IDE"; R=1
fi
rm -rf "$D"; exit $R
