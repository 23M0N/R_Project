#!/bin/sh
# =============================================================================
# entrypoint.sh - Injection de la configuration MySQL puis démarrage de Shiny
# =============================================================================
# Les variables DB_* sont fournies par Docker Compose (.env). Elles sont
# recopiées dans /home/shiny/.Renviron pour que le processus R lancé par
# l'utilisateur shiny les lise via Sys.getenv(), comme en local.
# =============================================================================
set -eu

: "${DB_HOST:?DB_HOST est requis}"
: "${DB_PORT:?DB_PORT est requis}"
: "${DB_NAME:?DB_NAME est requis}"
: "${DB_USER:?DB_USER est requis}"
: "${DB_PASSWORD:?DB_PASSWORD est requis}"

RENVIRON_FILE="/home/shiny/.Renviron"

# Échappe les guillemets doubles pour une valeur .Renviron entre guillemets.
echapper_valeur() {
  printf '%s' "$1" | sed 's/"/\\"/g'
}

mkdir -p /home/shiny

(
  umask 077
  {
    printf 'DB_HOST="%s"\n' "$(echapper_valeur "$DB_HOST")"
    printf 'DB_PORT="%s"\n' "$(echapper_valeur "$DB_PORT")"
    printf 'DB_NAME="%s"\n' "$(echapper_valeur "$DB_NAME")"
    printf 'DB_USER="%s"\n' "$(echapper_valeur "$DB_USER")"
    printf 'DB_PASSWORD="%s"\n' "$(echapper_valeur "$DB_PASSWORD")"
  } > "$RENVIRON_FILE"
)

chmod 600 "$RENVIRON_FILE"
if [ "$(id -u)" = "0" ]; then
  chown shiny:shiny "$RENVIRON_FILE" /home/shiny
fi

# La commande par défaut est /init, le superviseur s6 de l'image rocker/shiny :
# il lance Shiny Server (applications exécutées avec l'utilisateur shiny via la
# directive run_as) et redirige les logs vers la sortie standard du conteneur.
exec "$@"
