#!/usr/bin/env bash
set -euo pipefail

data_dir=${VAULTWARDEN_BACKUP_DATA_DIR:-/var/lib/vaultwarden}
bucket=${VAULTWARDEN_BACKUP_BUCKET:-gs://nequi-nas-i/vaultwarden}
key_file=${GCS_KEY_FILE:-/etc/gcs/serviceaccount.json}
recipient=${VAULTWARDEN_BACKUP_RECIPIENT:?VAULTWARDEN_BACKUP_RECIPIENT is required}
destination="$bucket/vaultwarden-$(date -u +%Y%m%dT%H%M%SZ).tar.gz.age"
restart=false

cleanup() {
  status=$?
  trap - EXIT
  if [ "$restart" = true ]; then
    systemctl start vaultwarden.service || true
  fi
  exit "$status"
}
trap cleanup EXIT

if systemctl is-active --quiet vaultwarden.service; then
  restart=true
  systemctl stop vaultwarden.service
fi

test -d "$data_dir"

gcloud auth activate-service-account --key-file "$key_file"

tar -C "$data_dir" --exclude='./tmp' -czf - . |
  age --encrypt --recipient "$recipient" |
  gcloud storage cp - "$destination"

if [ "$restart" = true ]; then
  systemctl start vaultwarden.service
  restart=false
fi
