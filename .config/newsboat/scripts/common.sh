# Shared helpers for the newsboat image scripts (sourced, not run).

# Fresh download dir in tmpfs; dirs older than an hour are dropped.
nb_tmpdir() {
  local base="${XDG_RUNTIME_DIR:-/tmp}/newsboat-images"
  mkdir -p "$base"
  find "$base" -mindepth 1 -maxdepth 1 -type d -mmin +60 -exec rm -rf {} + 2>/dev/null
  mktemp -d "$base/XXXXXX"
}

# nb_fetch URL DEST_WITHOUT_EXT -> prints the saved path (extension from the
# server's content type), or nothing when it is not an image.
nb_fetch() {
  local url=$1 dest=$2 type ext
  type=$(curl -sfL --max-time 20 --max-filesize 25000000 -A "Mozilla/5.0" \
    -o "$dest.part" -w '%{content_type}' -- "$url") || { rm -f "$dest.part"; return; }
  case "${type%%;*}" in
    image/jpeg) ext=jpg ;; image/png) ext=png ;; image/gif) ext=gif ;;
    image/webp) ext=webp ;; image/avif) ext=avif ;; image/svg+xml) ext=svg ;;
    image/*) ext=${type#image/}; ext=${ext%%;*} ;;
    *) rm -f "$dest.part"; return ;;
  esac
  mv "$dest.part" "$dest.$ext" && echo "$dest.$ext"
}

# Reads newsboat's rendered article on stdin, prints "N URL" per image link.
nb_image_links() {
  sed -nE 's/^\[([0-9]+)\]: (.+) \(image\)$/\1 \2/p'
}
