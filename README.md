# wayland4s

[Wayland](https://wayland.freedesktop.org/) client bindings for Scala 3 (JVM and Scala Native), with optional [Cats Effect](https://typelevel.org/cats-effect/) support.

## Requirements

- Scala >= 3.9.0
- Linux with libwayland >= 1.20 (`libwayland-client.so`)
- JDK >= 25 (run with `--enable-native-access=ALL-UNNAMED`) or Scala Native 0.5.13

## Dependencies

Use `wayland4s-core` for the synchronous API or `wayland4s-cats` for Cats Effect.
Both include bindings for the core Wayland protocol.

| Optional bindings | Synchronous API           | Cats Effect                    |
| ----------------- | ------------------------- | ------------------------------ |
| wayland-protocols | `wayland4s-protocols`     | `wayland4s-protocols-cats`     |
| wlr-protocols     | `wayland4s-protocols-wlr` | `wayland4s-protocols-wlr-cats` |
| libwayland-egl    | `wayland4s-egl`           | `wayland4s-egl-cats`           |

For example, [simple-window](examples/simple-window/src/SimpleWindow.scala) uses Cats Effect and `xdg-shell` from wayland-protocols.

### sbt

```scala
libraryDependencies += "com.idkidknow" %% "wayland4s-cats" % "0.1.0-M2"

// optional wayland-protocols bindings
libraryDependencies += "com.idkidknow" %% "wayland4s-protocols-cats" % "0.1.0-M2"
```

For Scala Native with sbt 1.x, change `%%` to `%%%`.

### Scala CLI

```scala
//> using dep com.idkidknow::wayland4s-cats::0.1.0-M2

// optional wayland-protocols bindings
//> using dep com.idkidknow::wayland4s-protocols-cats::0.1.0-M2
```

### Mill

```scala
def mvnDeps = Seq(
  mvn"com.idkidknow::wayland4s-cats::0.1.0-M2",
  // optional wayland-protocols bindings
  mvn"com.idkidknow::wayland4s-protocols-cats::0.1.0-M2",
)
```

## Custom protocols

Run `wayland4s-scanner` on the JVM to generate Scala sources for either platform.
Use the same version as the wayland4s libraries in your project.

```sh
scala-cli run --dep com.idkidknow::wayland4s-scanner:0.1.0-M2 \
  --main-class wayland4s.scanner.Scanner -- \
  core --package example.protocol --output Protocol.scala protocol.xml
```

Compile `Protocol.scala` with `wayland4s-core`. For Cats Effect, also run the
`cats` command with `--core-package example.protocol`, a different `--package`
and a separate output file. Compile both files with `wayland4s-cats`.
