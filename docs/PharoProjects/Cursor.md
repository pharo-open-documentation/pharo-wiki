# Cursor

The `Cursor` class in Pharo manages the display of the cursor on the screen.

It is possible to change the way it looks and we will explain how here.

To select the cursor you want you can check the class side of the `Cursor` class, in the "constants" protocol.

The common way to change the look of the cursor is to change it for the execution of a block and then set it back to the original cursor. To do that you can use the `showWhile:` method. It answers the value of the block.

```Smalltalk
Cursor wait showWhile: [ 3 seconds wait ]
```

In a Spec application, the same can be done without naming a cursor:

```Smalltalk
SpApplication new showWaitCursorWhile: [ 3 seconds wait ]
```

In your own presenters, send `showWaitCursorWhile:` to `self application` instead of creating an application.

It might be needed to have full control on the cursor without using a block. To do that `HandMorph`, the morph that represents the mouse, implements methods to help with the management of cursors. In the following code, `self` can be any object (`#currentHand` is defined on Object).

```Smalltalk
self currentHand showTemporaryCursor: Cursor wait.
self flag: #doSomethingHere.
self currentHand showTemporaryCursor: nil. "Reset the cursor to the normal one"
```

A temporary cursor can also be any `Form`, such as an icon: `self currentHand showTemporaryCursor: (self iconNamed: #pharo)`.

It is also possible to create a cursor. It is a black and white image of 16 by 16 pixels, described by one number for each row. The offset is the opposite of the position of the point that clicks, here the center of a cross:

```Smalltalk
| row line cross |
row := 2r0000000110000000.
line := 2r0011111111111100.
cross := Cursor
	extent: 16 @ 16
	fromArray: { 0. 0. row. row. row. row. row. line. line. row. row. row. row. row. 0. 0 }
	offset: -8 @ -8.
cross withMask showWhile: [ 3 seconds wait ]
```

`withMask` adds a white border around the cursor, to see it on a dark background.
