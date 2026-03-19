# :curly_loop: _Depdot_: a Haskell import graph visualizer

`depdot` generates a DOT graph that represents the hierarchy between different
parts of a codebase. Each node is a folder; an edge between two folders
indicates that some of the modules within the first folder import some of the
modules within the second folder, regardless of their respective depths. This
indicates a logical dependency between those two folders.

Ideally, a codebase should be an acyclic graph: there should be a clear
topological order of the folders. It isn't always the case, and the goal of
`depdot` is to make those cycles easy to visualize. `depdot` detects the most
trivial ones (when two folders directly depend on one another) and highlights
those edges in the graph.

### Installation

TODO

### Usage

```
$ depdot [folders] | dot -Tpng -ofolders.png
```

### Example

In the [example folder](example), we have the following imports:
  - file `A1/B1/C1/Qux.hs` imports file `A1/B2/Bar.hs`;
  - file `A1/B2/Bar.hs` imports file `A1/B1/Baz.hs`;
  - file `A2/Foo.hs` imports file `A1/B2/Bar.hs`.

This can be summarized as:
  - the `A2` folder depends on the `A1` folder;
  - within `A1`, `B1` and `B2` depend on one another.

Running `depdot` on the [example folder](example) results in the following:

![example of a graph](example/folders.png)
