#!/bin/sh

buttercup="$(dirname "$(find ~/.emacs.d | grep "/buttercup.el$" | tail -1)")"
dash="$(dirname "$(find ~/.emacs.d | grep "/dash.el$" | tail -1)")"

cat <<INFO
════════════════════════════════════════════════════════════════════════════════
 _     _ _
| |   (_) |
| |__  _| |_ ___
| __ \| | __/ _ \
| |_) | | ||  __/
|_.__/|_|\__\___|
 _            _
| |          | |
| |_ ___  ___| |_ ___
| __/ _ \/ __| __/ __|
| ||  __/\__ \ |_\__ \
 \__\___||___/\__|___/

────────────────────────────────────────────────────────────────────────────────
Required packages present:
Buttercup: $buttercup
Dash: $dash
════════════════════════════════════════════════════════════════════════════════
$(emacs --version)
════════════════════════════════════════════════════════════════════════════════
INFO

emacs --batch \
  -eval "(add-to-list 'load-path \"${dash}\")" \
  -eval "(add-to-list 'load-path \"${buttercup}\")" \
  -eval "(add-to-list 'load-path \".\")" \
  -l dash \
  -l buttercup \
  -l ./bite.el \
  -l ./tests/bite-test.el \
  --eval "(buttercup-run)"
exitcode=$?

echo "
════════════════════════════════════════════════════════════════════════════════"
exit $exitcode
