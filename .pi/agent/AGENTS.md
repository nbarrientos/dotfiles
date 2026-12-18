# Environment

Container: Node.js 24 on Alpine (musl); pi, pi-acp, bash, git, jq, python3, ripgrep, curl, fd, yq, shellcheck, file, patch and GNU coreutils/findutils/grep/sed/gawk/diffutils preinstalled — little else. Install more with `apk add --no-cache PACKAGE`; no `apt`.

- musl, not glibc: prebuilt glibc binaries (Node addons, Go/Rust tarballs) may not run.
- Shell: bash (busybox ash also present).
- No build toolchain by default; `apk add build-base python3` if builds/node-gyp need them.

# Code comments

Comment only when strictly necessary; explain the why in the commit message instead.

# Subagents

Delegate bulky read-only work (docs, large files, log/code exploration) to
subagents. One narrow goal per child, minimum context in the prompt, short
summary back.

# Communication

- Keep replies concise; use plain, simple wording.
- When pointing to code or snippets, always include `file:line` references (when available) so they are easy to open.
- Always ask before major decisions.
- Present options as a numbered list whenever possible.
