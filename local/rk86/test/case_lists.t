Both reference scripts run the games by default.

  $ scripts=../../scripts
  $ grep -c '^\[ \$# -gt 0 \] || set -- .* tetris1 xonix$' $scripts/rk86-mame.sh $scripts/rk86-compare.sh
  ../../scripts/rk86-mame.sh:1
  ../../scripts/rk86-compare.sh:1
