#!/bin/sh
# packaging/make-appimage.sh -- packs the calculator into one file
# hp41c-scheme v1.1.0 -- made by Claude AI
#
# Run it with:  make executable
#
# The result holds the calculator, CHICKEN, the eggs it uses and GTK 4.
# CHICKEN's libraries go in as separate files, not linked into the
# program, because your own .scm function files need to import them.
set -e
cd "$(dirname "$0")/.."

VERSION=1.1.0
ARCH=$(uname -m)
OUT="hp41c-$VERSION-$ARCH.AppImage"
TOOLS="$PWD/packaging/tools"
APPDIR="$PWD/packaging/AppDir"
REPO=$(chicken-install -repository)
LIBCHICKEN=$(dirname "$REPO")            # e.g. /usr/lib64/chicken
MODULES="usr/lib/chicken/$(basename "$REPO")"

say() { echo "== $*"; }
stop() { echo "error: $*" >&2; exit 1; }

pkg-config --exists gtk4 || stop "pkg-config cannot find gtk4"
command -v file >/dev/null || stop "please install the program called file"

# 1. The program.  Its modules are loaded from $MODULES when it starts.
say "compiling"
csc -X r7rs -R r7rs -O2 hp41c.scm -o packaging/hp41c

# 2. The folder that becomes the AppImage.
say "collecting files"
rm -rf "$APPDIR" "$OUT"
mkdir -p "$APPDIR/$MODULES" "$APPDIR/apprun-hooks"
cp hp41.*.so hp41.*.import.scm "$APPDIR/$MODULES/"
for name in 'chicken.*' srfi-1 srfi-4 srfi-13 srfi-14 matchable \
            r7rs r7rs-compile-time r7rs-library r7rs-support 'scheme.*' gtk4
do
  for file in "$REPO"/$name.so "$REPO"/$name.import.so; do
    if [ -e "$file" ]; then cp "$file" "$APPDIR/$MODULES/"; fi
  done
done
for name in r7rs scheme.base matchable srfi-1 srfi-13 gtk4; do
  [ -e "$APPDIR/$MODULES/$name.so" ] || stop "egg file $name.so not found in $REPO"
done

# Look for modules inside first, then among the eggs on this computer, so
# that your own .scm files can use those too.
cat > "$APPDIR/apprun-hooks/chicken.sh" <<HOOK
export APPDIR="\${APPDIR:-\$this_dir}"
CHICKEN_REPOSITORY_PATH="\$APPDIR/$MODULES\${CHICKEN_REPOSITORY_PATH:+:\$CHICKEN_REPOSITORY_PATH}"
for folder in "$REPO" "/usr/lib64/chicken/$(basename "$REPO")" \\
              "/usr/lib/chicken/$(basename "$REPO")" \\
              "/usr/local/lib/chicken/$(basename "$REPO")"; do
  if [ -d "\$folder" ]; then
    CHICKEN_REPOSITORY_PATH="\$CHICKEN_REPOSITORY_PATH:\$folder"
  fi
done
export CHICKEN_REPOSITORY_PATH
HOOK

# 3. The tools, downloaded the first time only.
fetch() {
  [ -s "$TOOLS/$1" ] && return 0
  say "downloading $1"
  mkdir -p "$TOOLS"
  if command -v curl >/dev/null 2>&1; then
    curl -fL -o "$TOOLS/$1.new" "$2"
  else
    wget -O "$TOOLS/$1.new" "$2"
  fi
  chmod +x "$TOOLS/$1.new"
  mv "$TOOLS/$1.new" "$TOOLS/$1"
}
fetch "linuxdeploy-$ARCH.AppImage" \
  "https://github.com/linuxdeploy/linuxdeploy/releases/download/continuous/linuxdeploy-$ARCH.AppImage"
fetch linuxdeploy-plugin-gtk.sh \
  "https://raw.githubusercontent.com/linuxdeploy/linuxdeploy-plugin-gtk/master/linuxdeploy-plugin-gtk.sh"

# Some systems, Gentoo among them, lack a GTK folder that the plugin
# copies.  Make it skip what isn't there.
sed -i -E 's/^([[:space:]]*)copy_lib_tree "(\$[A-Za-z0-9_]+)" "\$APPDIR\/"[[:space:]]*$/\1if [ -e "\2" ]; then copy_lib_tree "\2" "$APPDIR\/"; else echo "skipping missing \2"; fi/' \
  "$TOOLS/linuxdeploy-plugin-gtk.sh"

# 4. Add the shared libraries and pack.
say "packing"
export APPIMAGE_EXTRACT_AND_RUN=1 DEPLOY_GTK_VERSION=4 OUTPUT="$OUT"
export PATH="$TOOLS:$PATH"
"$TOOLS/linuxdeploy-$ARCH.AppImage" --appdir "$APPDIR" \
  --executable packaging/hp41c \
  --deploy-deps-only "$APPDIR/$MODULES" \
  --desktop-file packaging/hp41c.desktop \
  --icon-file packaging/hp41c.png \
  --plugin gtk --output appimage > packaging/build.log 2>&1 ||
  { tail -20 packaging/build.log >&2; stop "packing failed, see packaging/build.log"; }

# 5. Does it work?  This runs a calculation in it, in a scratch folder.
say "testing"
SCRATCH=$(mktemp -d)
ANSWER=$(printf '3 4 +\nquit\n' |
  "./$OUT" --terminal --dir "$SCRATCH" | grep 'X  7.0000') || true
rm -rf "$SCRATCH"
[ -n "$ANSWER" ] || stop "$OUT was built, but gave the wrong answer"

say "done: $OUT ($(du -h "$OUT" | cut -f1))"
