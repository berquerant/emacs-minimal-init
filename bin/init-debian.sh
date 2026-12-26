#!/bin/bash

set -euo pipefail

: "${EMACSD:=${HOME}/.emacs.d}"
readonly target_dir="${EMACSD}/site-lisp/emacs-minimal-init"
readonly init_el="${EMACSD}/init.el"

mkdir -p "${EMACSD}/site-lisp"
if [ -d "${target_dir}/.git" ]; then
  git -C "${target_dir}" pull --ff-only
else
  git clone "https://github.com/berquerant/emacs-minimal-init.git" "${target_dir}"
fi

touch "${init_el}"
if ! grep -Fq "(require 'minimal-init)" "${init_el}"; then
  cat <<'EOS' >> "${init_el}"

(add-to-list 'load-path (expand-file-name "site-lisp/emacs-minimal-init" user-emacs-directory))
(require 'minimal-init)
(minimal-init-setup)
EOS
fi
