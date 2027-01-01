# Basic interactions with the OS
This page describes basic interactions with the OS. The code snippets below are built-in: you do not need to install an external project to use them.


## Execute shell command
The following code executes a shell command and waits for its end. It returns the result of the C function `system()`: `0` if the execution of the command is successful.

```Smalltalk
LibC uniqueInstance
	system: 'echo "foo" >> /tmp/foo.txt'
```

> Note: On Linux and macOS, a result other than `0` is not directly the exit code of the command. The exit code is in the high byte, so a command that ends with `exit 3` returns `768`. Use `result >> 8` to get it.

To retrieve the output of a command directly in Pharo, use `#resultOfCommand:`

```Smalltalk
LibC uniqueInstance
	resultOfCommand: 'echo "foo"'. "'foo
'"
```

## Write environment variable
The environment behaves similarly to a dictionary when it comes to writing a variable.

```Smalltalk
OSEnvironment current at: 'FOO' put: 'bar'.
OSEnvironment current at: 'FOO' ifAbsentPut: 'bar'
```

> Note: You can also find `Smalltalk os environment` in existing code. It works in every version, but it is deprecated since Pharo 14. `OSEnvironment current` works from Pharo 9 to 15.

## Read environment variable
As for writing a variable, the environment provides an API similar to `Dictionary` to read a variable.

```Smalltalk
OSEnvironment current at: 'FOO'.
OSEnvironment current at: 'FOO' ifAbsent: [ 'Nope :-(' ].
OSEnvironment current at: 'FOO' ifPresent: [ :value | "Do something interesting." ]
```

`at:` raises a `KeyNotFound` error if the variable does not exist.
