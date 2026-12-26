# Sourced by steps 1, 3 and 4 before any system changes.
if (( $# == 0 )); then
  headless=0
elif (( $# == 1 )) && [[ $1 == --headless ]]; then
  headless=1
else
  print -u2 "Usage: ${ZSH_SCRIPT:t} [--headless]"
  return 2
fi
