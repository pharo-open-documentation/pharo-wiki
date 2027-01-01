# Must know for beginners

This page gathers what the Pharo community thinks is important to know as a Pharo beginner.


## Navigate into the code

Pharo offers a lot of ways to navigate in the code, and most of those are used daily by Pharo developers. This section will highlight the most important ones.

### Browse, Senders and Implementors

When reading code we often need to open an entity or to check who is using an entity. To do that, Pharo has different commands:

* **Browse** (`CMD/CTRL + b`): This command will open a new system browser on the class you are currently focusing on. In a text editor, it evaluates the selection and browses the class of the result
* **Senders/References** (`CMD/CTRL + n`): This command will open a message browser with all the methods calling the method/symbol you are currently focusing on, or, in the case where you are focusing on a class, the references to this class. 
* **Implementors** (`CMD/CTRL + m`):  This command will open a message browser with all the methods whose name is the name of the method/symbol you are currently focusing on, or, in the case where you are focusing on a class, it will open this class like **Browse**

Alternatively, it is possible to navigate the code using the mouse and the keyboard. In most text editors of Pharo you can hold a key and click on a word to browse senders, implementors, classes and references.

On macOS, this key is `CMD`. On Windows and Linux, it depends on the version of Pharo:

=== "Pharo 13 and later"

    Hold `CTRL`.

=== "Pharo 10 to 12"

    Hold the `Windows` key (also called `Super`).

=== "Pharo 9"

    Hold `ALT`.

This key and a click allow one to:

- Browse the implementors when you click on a method.
- Browse the class when you click on a class.
- Browse the class or implementors of a method represented by a symbol when you click on a symbol.

The same key with `SHIFT` and a click allows one to:

- Browse the senders when you click on a method.
- Browse the references to a class when you click on a class.
- Browse the references to a class or senders of a method represented by a symbol when you click on a symbol.

### Method source with it

It often happens that we want to see how a feature is done, or we want to edit something but we do not know *where* the implementation is. If we have the name of a menu, for example, we can use it to find every location in the image where the name of the menu is written. 

To do that we need to open a playground, type the text and select it (or select some text in any editor), then right-click and choose `Code search` then `Method source with it`.

This will open a message browser with all the methods and class comments containing the text we are looking for.

## Interrupt the Pharo process

Pharo currently runs in one native thread. If you launch a method taking a lot of time to run, or if you have an infinite loop in your code, you might want to interrupt the process. 

It is possible to do that in Pharo with the shortcut `CMD + .` on macOS and `CTRL + .` or `ALT + .` on Windows and Linux.

> This feature will work in most cases. However, sometimes it might not work, e.g. when faulty code would have taken up too much memory, or when a process is executing outside of the VM (FFI calls).

## Debugging facilities

Pharo includes multiple ways to help with debugging. This section gives some of them.

`Object` implements multiple debugging messages that are useful. They can be sent to any object in your code:

- `#halt` : This method will stop the execution of your code when it is called and will open a debugger. (/!\ Do not use it in code called multiple times in a fork, or in system critical loops, because it can break your image. In this case, it is advisable not to save your image in this unstable state)
- `#haltOnce` : This method stops the execution and raises a debugger only on the first time it is called. To enable it once more, use `Menubar -> Debug -> Enable all break/inspect once`.
- `#haltIf:` : This method takes a block as a parameter. It will stop the execution and open the debugger if the block returns `true`.
- `#haltOnCount:` : This method takes a number as an argument, it will stop the execution and open the debugger only the time the count is reached. For example, `self haltOnCount: 3` stops at the third call and not at the next ones. To start the count again, execute `Halt resetHaltOnCount` since Pharo 12. In Pharo 9 to 11, this message has no effect: save the method again instead. Since Pharo 13, all the `haltOnCount:` of the image share the same counter and saving the method does not start it again, so execute `Halt resetHaltOnCount` before each use.
- `#inspect` : This message can be called on any object and will open an inspector for the receiver.
- `#inspectOnce` : This message works like `#haltOnce` for inspecting.

**Example**

```Smalltalk
myMethod

	| temp |
	self doSomething.

	"If you think an infinite loop might happen here, #haltOnCount: might help"
	self haltOnCount: 1000.

	temp := self doSomethingElse.

	"Inspect the first value of temp"
	temp inspectOnce.

	"Debug only in certain conditions"
	self haltIf: [ temp isNil ].

	1 to: 1000 do: [ :index |

		"I want to stop only one time here to check something."
		self haltOnce.

		self doSomethingWith: index ]
```
