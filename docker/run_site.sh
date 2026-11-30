#!/usr/bin/env bash
# Ejecuta una orden de loxofed en un sitio, sin red y con los datos en solo lectura.
#
# Uso sencillo (carpeta de trabajo con esta estructura; ver docs/GUIA_PASO_A_PASO.md):
#     mi_carpeta/
#       run_site.sh          <- este fichero
#       config.yml           <- configuracion del sitio
#       datos/               <- pacientes.csv y enfermedades.csv
#       consenso/            <- (solo ronda 2) carpeta recibida del nodo central
#       salida/              <- aqui se escriben los resultados (se crea sola)
#
#   ./run_site.sh comprobar    # revisa que todo esta listo (Docker en marcha, imagen cargada, ficheros)
#   ./run_site.sh qc           # control de calidad de las entradas (rapido)
#   ./run_site.sh round1       # ronda 1: estructura + agregados      -> salida/round1
#   ./run_site.sh round2       # ronda 2: ajuste sobre consenso/      -> salida/round2
#   ./run_site.sh report       # (re)genera salida/informe_local.html
#   ./run_site.sh simulate     # datos sinteticos en salida/sim para probar la instalacion
#
# Variables opcionales (si no se definen se usan las rutas de arriba):
#   LOXO_DATA, LOXO_CONFIG, LOXO_OUT, LOXO_CONSENSUS, LOXO_IMAGE (por defecto loxofed:0.7.7),
#   LOXO_MEM (limite de memoria del contenedor, p. ej. 8g; si no se define no se limita), LOXO_N / LOXO_SEED (simulate)
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
IMAGE="${LOXO_IMAGE:-loxofed:0.7.7}"
DATA="${LOXO_DATA:-$HERE/datos}"; CONFIG="${LOXO_CONFIG:-$HERE/config.yml}"
OUT="${LOXO_OUT:-$HERE/salida}"; CONS="${LOXO_CONSENSUS:-$HERE/consenso}"
cmd="${1:-ayuda}"; shift || true

fail() { echo; echo "ERROR: $*" >&2; exit 1; }
need_docker() {
  command -v docker >/dev/null 2>&1 || fail "No se encuentra Docker. Instala Docker Desktop y abrelo (ver la guia, apartado 2)."
  docker info >/dev/null 2>&1 || fail "Docker esta instalado pero no esta en marcha. Abre Docker Desktop, espera a que diga 'Engine running' y repite."
  docker image inspect "$IMAGE" >/dev/null 2>&1 || fail "La imagen $IMAGE no esta cargada. Ejecuta:  gunzip -c loxofed_<version>_image.tar.gz | docker load"
}
need_files() {
  [ -f "$CONFIG" ] || fail "No encuentro el fichero de configuracion: $CONFIG"
  [ -d "$DATA" ] || fail "No encuentro la carpeta de datos: $DATA"
  [ -f "$DATA/pacientes.csv" ] || fail "Falta $DATA/pacientes.csv (el fichero debe llamarse exactamente pacientes.csv)"
  [ -f "$DATA/enfermedades.csv" ] || fail "Falta $DATA/enfermedades.csv (el fichero debe llamarse exactamente enfermedades.csv)"
}
case "$cmd" in qc|round1|round2|report|simulate) mkdir -p "$OUT" ;; esac
[ -d "$OUT" ] && OUT="$(cd "$OUT" && pwd)"
# --user: los ficheros de salida pertenecen a quien ejecuta; --network none: el contenedor no tiene red
base=(docker run --rm --network none --tmpfs /tmp --user "$(id -u):$(id -g)" -v "$OUT":/output)
[ -n "${LOXO_MEM:-}" ] && base+=(--memory "$LOXO_MEM")

case "$cmd" in
  comprobar)
    echo "Carpeta de trabajo: $HERE"
    need_docker; echo "OK  Docker en marcha y imagen $IMAGE cargada"
    need_files; echo "OK  config.yml, datos/pacientes.csv y datos/enfermedades.csv encontrados"
    [ -d "$CONS" ] && echo "OK  carpeta consenso/ presente (ronda 2)" || echo "--  carpeta consenso/ no presente (solo se necesita en la ronda 2)"
    echo; echo "Todo listo. Siguiente paso:  ./run_site.sh qc" ;;
  simulate)
    need_docker
    "${base[@]}" "$IMAGE" simulate --out /output/sim --n "${LOXO_N:-5000}" --seed "${LOXO_SEED:-1}" ;;
  qc|round1|round2)
    need_docker; need_files
    mounts=(-v "$DATA":/data:ro -v "$(cd "$(dirname "$CONFIG")" && pwd)":/config:ro)
    args=("$cmd" --config "/config/$(basename "$CONFIG")")
    if [ "$cmd" = round2 ]; then
      cons="${1:-$CONS}"
      [ -f "$cons/manifest.json" ] || fail "No encuentro la carpeta consenso/ ($cons). Es la que te envia el nodo central tras la ronda 1; debe contener manifest.json."
      mounts+=(-v "$(cd "$cons" && pwd)":/consensus:ro); args+=(--consensus /consensus)
    fi
    "${base[@]}" "${mounts[@]}" "$IMAGE" "${args[@]}"
    echo
    case "$cmd" in
      qc)     echo "QC terminado. Revisa los avisos (WARN/ERROR) de arriba; los detalles estan en $OUT/qc.csv y $OUT/qc_catalogo.csv"
              echo "Si todo es correcto, siguiente paso:  ./run_site.sh round1" ;;
      round1) echo "Ronda 1 terminada. ENVIA al nodo central SOLO la carpeta: $OUT/round1  (comprimida en un .zip)"
              echo "Revisa antes los avisos del QC (qc.csv y qc_catalogo.csv dentro de esa carpeta)." ;;
      round2) echo "Ronda 2 terminada. ENVIA al nodo central SOLO la carpeta: $OUT/round2  (comprimida en un .zip)"
              echo "El informe de tu sitio esta en: $OUT/informe_local.html (puedes abrirlo con el navegador)." ;;
    esac ;;
  report)
    need_docker
    [ -f "$CONFIG" ] || fail "No encuentro $CONFIG"
    mounts=(-v "$(cd "$(dirname "$CONFIG")" && pwd)":/config:ro); args=(report --config "/config/$(basename "$CONFIG")")
    cons="${1:-$CONS}"
    if [ -f "$cons/manifest.json" ]; then mounts+=(-v "$(cd "$cons" && pwd)":/consensus:ro); args+=(--consensus /consensus); fi
    "${base[@]}" "${mounts[@]}" "$IMAGE" "${args[@]}" ;;
  ayuda|help|-h|--help)
    sed -n '2,24p' "$0" | sed 's/^# \{0,1\}//' ;;
  *) fail "Orden desconocida: $cmd   (usa: comprobar, qc, round1, round2, report, simulate)" ;;
esac
