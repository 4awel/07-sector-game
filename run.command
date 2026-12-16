#!/bin/sh
set -eu
cd "$(dirname "$0")"
export PATH="$PATH:/opt/homebrew/bin:/usr/local/bin:/Applications/SWI-Prolog.app/Contents/MacOS"
if ! command -v swipl >/dev/null; then
  export PATH="$PATH:$PWD/../../work/bin"
fi
for tool in java javac clojure swipl; do
  command -v "$tool" >/dev/null || { echo "Не найден $tool. См. README.md"; exit 1; }
done
mkdir -p .build
javac -encoding UTF-8 -d .build src/arena/Renderer.java
if [ "${1:-}" = test ]; then
  swipl -q -g "consult('bot_test.pl'),run_tests,halt" -t "halt(1)"
  exec clojure -J-Djava.awt.headless=true -M -m arena.check
fi
exec clojure -M -m arena.main
