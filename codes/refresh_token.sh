#!/bin/bash
# Holt ein kurzlebiges Dropbox-Zugriffstoken und gibt es an die folgenden Schritte weiter.
# Das Repo ist oeffentlich: niemals Token oder die Antwort der API ausgeben.

RESPONSE=$(curl -s -X POST https://api.dropboxapi.com/oauth2/token \
  -u "$APP_KEY:$APP_SECRET" \
  -d grant_type=refresh_token \
  -d refresh_token=$REFRESH_TOKEN)

ACCESS_TOKEN=$(echo "$RESPONSE" | jq -r '.access_token // empty')

if [ -z "$ACCESS_TOKEN" ]; then
  echo "Kein Dropbox-Token erhalten: $(echo "$RESPONSE" | jq -r '.error_description // .error // "unbekannter Fehler"')"
  exit 1
fi

# Zuerst maskieren, damit GitHub den Wert in allen weiteren Logs ersetzt.
echo "::add-mask::$ACCESS_TOKEN"
echo "DROPBOX_ACCESS_TOKEN=$ACCESS_TOKEN" >> "$GITHUB_ENV"
echo "Dropbox-Token erhalten."
