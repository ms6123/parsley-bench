Contains benchmarks for the "Jit Compilation for Parsley" thesis.
JSON benchmarks are based off the benchmarks found here https://github.com/typelevel/cats-parse
Lua benchmarks are bespoke

Run the JMH benchmarks with
```shell
sbt "Jmh/run"
```

Benchmark names are largely self-explanatory but Ugh10k is the large JSON and Countries is the small JSON.

LuaSimpleBench is the small Lua and LuaWoWBench is the large Lua.

`src/main/resources/prototypes.lua` and `src/main/resources/prototypes_error.lua` come from here https://github.com/WeakAuras/WeakAuras2/blob/a4bee077ec52059c35cf1272288b30c3e8aa0180/WeakAuras/Prototypes.lua
(which is why this repo is GPL).

Results for Parsley JIT require you having https://github.com/ms6123/parsley published to maven local and the version adjusted in `project/Dependencies.scala` accordingly.


Non JMH benchmarks are available in the `feature/other-platforms` branch, see its README for those.