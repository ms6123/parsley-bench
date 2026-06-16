Contains cross-platform benchmarks "Jit Compilation for Parsley" thesis.
JSON benchmarks are based off the benchmarks found here https://github.com/typelevel/cats-parse
Lua benchmarks are bespoke

Run the benchmarks with
```shell
sbt "benchJVM/run"
sbt "benchNative/run"
sbt "benchJS/run"
```

`src/main/resources/prototypes.lua` and `src/main/resources/prototypes_error.lua` come from here https://github.com/WeakAuras/WeakAuras2/blob/a4bee077ec52059c35cf1272288b30c3e8aa0180/WeakAuras/Prototypes.lua
(which is why this repo is GPL).

Results for Parsley JIT require you having https://github.com/ms6123/parsley published to maven local and the version adjusted in `project/Dependencies.scala` accordingly.