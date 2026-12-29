# Unique ownership in Blink

`Unique<T>` gives one binding or field responsibility for a heap allocation.
On the host, `T` can be a concrete class with scalar or owned fields, or a
fixed-size array of scalars or owners. Blink destroys each allocation once.

## Moving and borrowing today

| Parameter | Call | Effect |
| --- | --- | --- |
| `user: Unique<User>` | `consume(move user)` | The callee takes ownership |
| `user: &User` | `age(&user)` | The caller gives read-only access |
| `user: &mut User` | `birthday(&mut user)` | The caller gives exclusive, mutable access |

```blink
class User { let age: i32; }
fun age(user: &User) => i32 { return user.age; }
fun birthday(user: &mut User) { user.age += 1; }
fun consume(user: Unique<User>) {}

fun main() => i32 {
    let user = unique User { age = 41 };
    birthday(&mut user);
    let result = age(&user);
    consume(move user); // consume destroys user on return.
    return result;      // 42
}
```

Use `move` to transfer a named owner without destroying the object.
Fresh allocations and owning call results transfer directly.

A call argument borrow lasts through the remaining arguments and ends when
the call returns.
Readers can overlap. A mutable borrow excludes overlapping access, so Blink
rejects `update(&mut parent, &parent.child)`. Distinct fields can be borrowed
separately. Dynamic indices may overlap any element of the same array.
A callee can reborrow a parameter for another call. It cannot store, return,
capture, move, or free it. Functions can borrow uniquely owned class instances,
unique fixed-size scalar arrays, and stack or heap arrays of uniquely owned
class instances. For example, `&[Unique<User>; 2]` allows reading and
`&mut [Unique<User>; 2]` also allows mutation and element replacement.
Owners cannot be copied, freed manually, captured, stored in globals, or
transferred through C or CUDA signatures.

## Reassignment and destruction

- A read, borrow, or move requires a live owner on every reachable path,
  including loop iterations. Reassigning a mutable binding restores ownership.
- Replacement evaluates the destination and new value once, destroys the old
  value if still owned, then installs the replacement.
- On fallthrough, `return`, `break`, or `continue`, Blink destroys live owners
  in reverse binding order for each scope exited. It saves return values
  before cleanup and destroys discarded owning call results immediately.
- An optional `fun drop()` runs while all fields are live. Blink then destroys
  owned fields in reverse declaration order and frees the instance.
  Only Blink can call the destructor. Unmanaged `new` and `free` skip it.

## Owned fields, tuples, and arrays

Classes with owned fields require `unique` construction and explicit values
for every owned field. Tuples and arrays containing owners are move-only.
Partial moves such as `move pair[0]` are rejected. Destructure the whole tuple
with `let (user, _) = move pair;` to take one element and destroy discarded owners.

Initialize every owner in an array. Use an index to replace an element.
Cleanup visits elements from last to first. A heap array such as
`Unique<[Unique<User>; 2]>` also releases its storage. A stack array such as
`[Unique<User>; 2]` stays local to the function and releases only its elements.

## Borrowing array elements in loops

Use `&` to read each uniquely owned class instance and `&mut` to update it.
Both forms work with stack and heap arrays.

```blink
let users = unique [unique User { age = 19 }, unique User { age = 21 }];
for &mut user in users {
    birthday(&mut user);
}
let total = 0;
for &user in users {
    total += user.age;
}
return total; // 42
```

Blink evaluates the array expression once. Each iteration borrows one element
until the body ends, including on `continue`, `break`, or `return`. The array
keeps ownership. The iterator can be reborrowed for a call, but cannot be
reassigned, stored, captured, returned, moved, or freed.

The current index could match any index into the same array. During a
read-only iteration, other reads such as `users[0].age` are allowed. During a
mutable iteration, access the element through `user` alone. Neither loop allows
replacing an element or moving or replacing the array or an owning parent.

Plain `for user in users` would copy an owner and is rejected. Use ordinary
iteration for scalar values and indices for arrays of owning tuples.

## Explicit method receivers (planned)

Today, ordinary methods require unmanaged receivers. The planned syntax
declares access explicitly. Blink will supply the receiver at the call site.

| Declaration | Call | Unmanaged `User` | `Unique<User>` | `&User` | `&mut User` |
| --- | --- | --- | --- | --- | --- |
| `fun legacy()` | `user.legacy()` | Yes | No | No | No |
| `fun getAge(&this) => i32` | `user.getAge()` | Yes | Yes | Yes | Yes |
| `fun birthday(&mut this)` | `user.birthday()` | Yes | Yes | No | Yes |

Programmers remain responsible for unmanaged lifetimes and aliases.

## Compiler implementation

[Ownership](frontend/src/ownership/) runs after typing, including under
`-check-only`. It guards conditional cleanup with null checks for pointers
and hidden flags for tuples. Desugaring erases ownership and borrow types
and lowers generated `Drop` statements to `Free`.

## What’s left beyond method receivers

| Area | Work still open |
| --- | --- |
| Whole aggregates | Add tuple borrows and borrowing of arrays containing owning tuples. |
| Local borrows | Decide when a local reference expires. Prevent moves or replacement of its owner until then. |
| Borrowed results | Tie a returned reference to an input. Reject references to locals destroyed on return. |
| Borrowed fields | Keep the referenced object alive for as long as the field can be used. |
| Closure captures | Limit borrowed captures to the source lifetime. For move captures, make the closure responsible for cleanup. |
| Partial moves | Track which fields or elements remain live and destroy only those. |
| Interface owners | Preserve the concrete cleanup function when ownership passes through an interface. |
| Standard library | Define `get`, `reset`, `release`, and `swap`, including how to represent an empty owner after release. |
