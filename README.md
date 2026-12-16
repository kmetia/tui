# tui

A generic terminal-UI library for Clojure/Babashka, built on the hikap hiccup
engine and the reakt reactive engine: components, Hiccup DSL, input handling,
rendering and the terminal hosts.

Package reference: [src/kmet/tui/tui.md](src/kmet/tui/tui.md).

## Checks

    bb lint
    jolt lint
    bb test
    jolt test

The JVM test classpath is `clojure -M:test`; it opens a REPL, where you can
require the test namespaces and run `clojure.test/run-tests`. There is no
separate JVM test runner equivalent to the `bb`/`jolt` tasks.
The test alias uses the sibling `../hikap` and `../reakt` checkouts.

## License

Copyright © 2026 — present Marko Kocic <marko@euptera.com>

Licensed under the Eclipse Public License 2.0 ([EPL-2.0](LICENSE)).
