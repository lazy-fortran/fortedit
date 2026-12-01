#!/bin/sh
# Publish the browser build (web/build.sh) at https://edit.sloppy.at/ as a new
# release; the previous one stays for a rollback by symlink.
#   deploy/deploy.sh [BUILDDIR]
set -eu
root=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
web=${1:-$root/build/web}
target=${FORTEDIT_SSH_TARGET:-root@sloppy}
for f in index.html main.js main.wasm fortui.css; do test -s "$web/$f"; done
archive=$(mktemp)
trap 'rm -f "$archive"' EXIT HUP INT TERM
COPYFILE_DISABLE=1 tar -C "$web" --exclude=obj -czf "$archive" index.html main.js main.wasm fortui.css
scp -q "$archive" "$target:/tmp/fortedit-web.tgz"
scp -q "$root/deploy/nginx.conf" "$target:/tmp/fortedit-nginx.conf"
ssh "$target" 'bash -s' <<'REMOTE'
set -euo pipefail
domain=edit.sloppy.at
release=/srv/fortedit/releases/$(date -u +%Y%m%dT%H%M%SZ)
mkdir -p "$release" /var/www/html
tar -xzf /tmp/fortedit-web.tgz -C "$release"
rm -f /tmp/fortedit-web.tgz
chown -R root:root "$release"
find "$release" -type d -exec chmod 0755 {} +
find "$release" -type f -exec chmod 0644 {} +
if [ ! -s "/etc/letsencrypt/live/$domain/fullchain.pem" ]; then
    cat > /etc/nginx/sites-available/fortedit-bootstrap.conf <<'BOOT'
server {
    listen 80;
    listen [::]:80;
    server_name edit.sloppy.at;
    location ^~ /.well-known/acme-challenge/ { root /var/www/html; }
    location / { return 404; }
}
BOOT
    ln -sfn /etc/nginx/sites-available/fortedit-bootstrap.conf /etc/nginx/sites-enabled/fortedit-bootstrap.conf
    nginx -t
    systemctl reload nginx
    certbot certonly --webroot -w /var/www/html -d "$domain" --non-interactive --agree-tos --keep-until-expiring
    rm -f /etc/nginx/sites-enabled/fortedit-bootstrap.conf /etc/nginx/sites-available/fortedit-bootstrap.conf
fi
mkdir -p /etc/letsencrypt/renewal-hooks/deploy
cat > /etc/letsencrypt/renewal-hooks/deploy/fortedit <<'HOOK'
#!/bin/sh
set -eu
case " ${RENEWED_DOMAINS:-} " in
    *" edit.sloppy.at "*) nginx -t && systemctl reload nginx ;;
esac
HOOK
chmod 0755 /etc/letsencrypt/renewal-hooks/deploy/fortedit
ln -sfn "$release" /srv/fortedit/current.next
mv -Tf /srv/fortedit/current.next /srv/fortedit/current
install -m 0644 /tmp/fortedit-nginx.conf /etc/nginx/sites-available/fortedit.conf
rm -f /tmp/fortedit-nginx.conf
ln -sfn /etc/nginx/sites-available/fortedit.conf /etc/nginx/sites-enabled/fortedit.conf
nginx -t
systemctl reload nginx
REMOTE
curl --fail --silent --show-error --retry 6 --retry-delay 2 --retry-all-errors https://edit.sloppy.at/ >/dev/null
printf '%s\n' 'https://edit.sloppy.at/'
