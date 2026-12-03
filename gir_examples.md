# GIR Examples

## Logical operators

### Logical AND
```
a() and b()
```
Becomes:
```
B1:
    %1 = Call a
    CondBr %1 B2 B3
B2:
    %2 = Call b
B3:
    %4 = LogicalAnd B1 B2 %2
```

### Logical OR
```
a() or b()
```
Becomes:
```
B1:
    %1 = Call a
    CondBr %1 B3 B2
B2:
    %2 = Call b
B3:
    %4 = LogicalOr B1 B2 %2
```

