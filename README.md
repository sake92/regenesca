

# Regenesca

Refactoring Generator of Source Code for Scala

"Refactoring" because it **does not blindly overwrite** previously generated files.  
It only *changes what it needs to*.  

This means you can **add your own code into the generated one**, as long as it *does not clash* with it.
The goal is to have a *minimally intrusive* code generator.

## How to use it?

See the [examples](/examples) folder


## How it works?

Regenesca is based on [Scalameta](https://scalameta.org/).

The principle is simple.  
You tell it what *source code* should be contained in a *particular file*, and then:
- if file doesn't exist -> write that code into it
- if file exists -> merge the existing scala code in a *mostly ad-hoc* way to achieve 99% of what you wanted with your code generator

The merge looks roughly as follows:
- same-named `class` -> merge their contents
- same-named `object` -> merge their contents
- same-named `package object` -> merge their contents
- `extension` with the same param types and at least one common method -> merge their contents
- same-named `enum` -> merge like a `class`; `case`s are matched by name, new ones go in their generated position
- same-named `type` -> overwrite it completely
- same-named `val`/`var` -> overwrite it completely
- `export` is added if a same one doesn't exist
- `val (a, b) = ..` is matched by all of its names
- same `def` -> merge internally OR overwrite it completely (`mergeDefBodies`)
- `class`/`object`/`trait` modifiers and parent types are added if missing
- annotations are merged by argument, wherever they are: the generated arguments are overwritten, the arguments and annotations you added are kept
- secondary constructors are matched by param types
- `import` is added if a same one doesn't exist
- `case`s are merged by their patterns
- comments are not preserved
- it ignores expressions when merging

### Keeping your code

Put a `// regenesca: keep` comment above a definition (or a statement, or a `case`) to leave all of it as it is:
```scala
// regenesca: keep
def findAll(): List[User] = myCustomQuery()
```
The generator will not change it, and will not add its own version next to it.
On a `class` it means that no members or params are added either.  
Above the `package` clause, at the top of a file, it keeps the whole file.

Single params can't be marked, mark the whole `class` or `def`.
You get an error if a comment can't be respected.

### Changed `def` signatures

By default a `def` is matched by its name and param types, and then by its name only (if it is not overloaded).
So when a param is added in the generated code, the existing `def` is updated.

If you want to keep the old one, e.g. for binary compatibility, match only by signature.
The changed `def` is then added as an overload:
```scala
SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature)
```

### Different settings for different files

Settings belong to a `SourceMerger`, so use one generator per group of files:
```scala
val modelsGenerator = RegenescaGenerator(SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature))
val clientsGenerator = RegenescaGenerator(SourceMerger(mergeDefBodies = false))
```

## Adopters

- [Squery generator](https://github.com/sake92/squery) from version 0.6.0
- [OpenApi4s generator](https://github.com/sake92/openapi4s)
