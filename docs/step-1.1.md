# Step 1.1: One file that runs anywhere

```sh
make executable
./hp41c-1.1.0-x86_64.AppImage
```

The file holds the calculator, CHICKEN, the eggs and GTK 4, so none of them has to be installed.
You can copy it anywhere, for example to `~/bin`.

```sh
./hp41c-1.1.0-x86_64.AppImage --terminal          # the terminal version
./hp41c-1.1.0-x86_64.AppImage --dir /some/folder  # keep everything elsewhere
```

It uses the same `~/.config/hp41c-scheme` folder as `make window`, so everything you have there
is in it too.

## What you need to build it

The gtk4 egg 1.3, the GTK 4 development files, the `file` program, and a network connection the
first time: the script downloads the packing tools `linuxdeploy` and its GTK plugin into
`packaging/tools`.

## If it doesn't start

- **A message about FUSE:** run it with `--appimage-extract-and-run`.
- **A message about GLIBC:** it was built on a newer Linux than the one it runs on. It needs a
  glibc at least as new as the builder's. Build it on the older one instead.

## Why not one plain program?

CHICKEN can link everything into a single program with `csc -static`. That works well for many
programs, but not for this one. Your `.scm` function files are read while the calculator runs, and
they start with `(import (scheme base) (hp41 user))`. A static program can't load modules, so that
line would fail.

An AppImage is a small file system in one file. The modules lie inside it as separate files, and a
setting tells CHICKEN where to look:

```sh
CHICKEN_REPOSITORY_PATH="$APPDIR/usr/lib/chicken/11:..."
```

After its own modules it also looks at the eggs installed on your computer, so your function files
can use those too.

## Read the code in this order

1. **`hp41c.scm`**: starts the window or the terminal.
2. **`packaging/make-appimage.sh`**: compile, collect, pack, test. The last part runs `3 4 +` in the
   finished file and checks for 7.

## Exercises

1. Run the AppImage with `--appimage-extract` and look around in `squashfs-root`.
2. Change the icon in `packaging/hp41c.svg`, make the `.png` again with
   `rsvg-convert -w 256 -h 256 packaging/hp41c.svg -o packaging/hp41c.png`, and rebuild.

<sub>v1.1.0 · made by Claude AI</sub>
