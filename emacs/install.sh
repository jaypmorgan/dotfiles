#!/usr/bin/env bash
# create symlinks to emacs.d directory
for FILE in *.el; do
    ln -s "$(pwd)/${FILE}" "${HOME}/.emacs.d/";
done
