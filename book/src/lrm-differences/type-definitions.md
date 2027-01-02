# Type Definitions

In the LRM, `IntegerTypeDefinition` and `FloatingTypeDefinition` are both aliases for `RangeConstraint`.
Since the two aliases would clash if copied verbatim into the modified ungrammar, a single `RangeConstraint` alternative is used instead.

```diff
- FloatingTypeDefinition
- IntegerTypeDefinition
```

```diff
ScalarTypeDefinition =
   EnumerationTypeDefinition
-| IntegerTypeDefinition
-| FloatingTypeDefinition
+| RangeConstraint
 | PhysicalTypeDefinition
```

## Incomplete Type Definition

For internal reasons, the `PrivateIncompleteTypeDefinition` and `ScalarIncompleteTypeDefinition` are inlined.

```diff
- PrivateIncompleteTypeDefinition
- ScalarIncompleteTypeDefinition
```

```diff
IncompleteTypeDefinition =
-  PrivateIncompleteTypeDefinition
-| ScalarIncompleteTypeDefinition
+  'private'
+| '<>'
 | DiscreteIncompleteTypeDefinition
 | IntegerIncompleteTypeDefinition
 | PhysicalIncompleteTypeDefinition
 | FloatingIncompleteTypeDefinition
 | ArrayIncompleteTypeDefinition
 | AccessIncompleteTypeDefinition
 | FileIncompleteTypeDefinition
```
