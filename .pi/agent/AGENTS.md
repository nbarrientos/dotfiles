# Environment

You'll be running inside a container built from the official Node.js 24
image on Alpine (musl libc), with pi, pi-acp, bash, git and ripgrep
preinstalled. Hence, only the bare minimum will be installed. However, if
you need utilities you can install them yourself with `apk add <package>`.
For instance, git is already available; other packages can be installed
with `apk add --no-cache <package>`.

Things to keep in mind:

- The image ships musl, not glibc: native binaries fetched prebuilt for
  glibc (e.g. some Node addons, Go or Rust release tarballs) may not run.
- The default shell is bash (busybox `ash` is also present); there is no
  `apt`/`apt-get`.
- There is no build toolchain by default. If you need one, install
  `build-base` (or a narrower subset) plus `python3` for node-gyp.
