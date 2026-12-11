# TIR - the Typed IR

`tir` is a new IR for Artic.
It was developed to address the difficulties faced when extending the existing AST representation to resolve polymorphism before the emitter.
Additionally, there are many features that we wanted to add to Artic over the years that would have proved impractical to handle in the AST: such as module signatures and implicit modules.

## Major design points

 * A-normal form: (almost) Everything is bound and referenced through variables
   * Not sea-of-nodes, retains program structure better than Thorin
   * Nominal nodes carry debug/location information and should not be moved/merged
   * Non-nominal (structural) nodes can be scheduled automatically
 * Type-checked at construction, all the time
 * Kind system: all nodes are divided into syntactical categories, the current ones are:
   * Types, mostly structural except for named user types
   * Values, have a Type, mostly nominal
   * Modules: A collection of declarations, that can be types, values, modules or polymorphic versions of those
   * Signatures, enumerate the members of a module we may not be able to resolve
   * Constructors: Introduce polymorphic variables
 * Expression grammar: Expr (e.g. ValueExpr, TypeExpr) terms can be either variable references or LetRec binders (or Seq in the case of Values)
   * They can only appear in a handful of places in the language grammar: At the top-level (ModExpr), inside the bodies of abstractions (Constructors, Value-level Functions)
   * The rewriter may eliminate them or introduce them again at the locations the grammar allows for them
 * Passes are implemented as rewrites
 * Polymorphism is eliminated before code generation

## Notes / Anti-design decisions

### No Forall

There is no forall type. This is because there are no _values_ of type forall - polymorphic value definitions are of kind `ctor(...) -> Value` and thus don't get typed.
The body of such constructor is itself typed and references the constructor parameters, which is sufficient for our inference needs.
The current language does not allow for polymorphic variables that are themselves polymorphic, except when bounded by an earlier polymorphic variable:

```
fn foo[T, mod M: S[T]]() = ...;
```

This is effectively syntactic sugar over the would-be syntax for multi-level polymorphism:

```
fn foo[T][mod M: S[T]]() = ...;
```

Where `foo` is a ((value constructor) constructor).

### Not Sea-of-Nodes

TIR does not have a mem monad and is meant to carry original program structure as unmangled as possible.
In particular, it is important that the contents of specialized polymorphic definitions get fully instantiated regardless of whether they contain the polymorphic variables or not.
This is to avoid the difficulties faced in Thorin when performing partial evaluation still results in sharing between what the programmer would intuitively think are duplicated definitions.

```
fn count[T](list: List[Option[T]]) -> i32 {
    // that allocation does not reference 'T' !
    // we obviously still want a different copy each time...
    let mut x: i32 = 0;
    for i in range(0, list.size) {
        if let Option[T]::Some(_) = list(i) {
            x += 1;
        }
    }
    x
}
```

Not having a graph-like IR also makes printing and reasoning about the code easier, for once.

### No optimizations

Artic is not meant to be an optimizing compiler, and as such the TIR machinery performs no expression simplification, code motion or constant folding for values whatsoever.
Some minimal automatic (re)scheduling of non-value kinded nodes is performed to keep compiler complexity down,
but strict focus is placed on not giving Artic any optimization responsibilities and instead maximizing the readability and keeping the structure of the IR close to the original program.
