# Refactoring in Pharo

## Introduction

Pharo offers many automatic refactoring tools. This tutorial presents what refactorings are, when and how to apply them, and the possible inconveniences to know before using them.

## What is refactoring?

Martin Fowler defines refactoring as: "... It is a disciplined technique to restructure an existing body of code, altering its internal structure without changing its external behavior" [1](#references). This means that before carrying out any type of refactoring in the code it is important to have complete test coverage to demonstrate that the code behavior does not change during the refactoring process.

## The most popular refactorings supported by Pharo

The refactorings are in the contextual menus of the system browser. Right-click on a package, a class, a method, a variable or a piece of source code to get them.
In the shortcuts of this page, **Meta+P, Meta+U** means: press **Meta+P**, then **Meta+U**.

> In the recent versions, some menu entries start with **(R)** or **(T)**. **(R)** is a refactoring: it checks that the behavior of the program does not change. **(T)** is a transformation: it changes the code without this guarantee. Since Pharo 13, some entries also start with **(Old refactor)**: they use the previous implementation of a refactoring. This page does not repeat the prefixes **(R)** and **(T)**.

| Refactoring | Supported in |
| ---------- | ---------- |
| [Rename](#rename)   | Package, Class, Method, Instance and Temporary Variable |
| [Extract](#extract)   | Method and Temporary Variable  |
| [Remove](#remove)| Package, Class, Method and Instance Variable |
| [Copy](#copy) | Package and Class |
| [Move](#move) | Class and method |
| [Inline](#inline) | Method and Temporary Variable |
| [Push up / Push down](#push-up-and-push-down) | Method and Instance Variable |
| [Replace](#replace) | Method |
| [Other refactorings](#other-refactorings) |  Class, Method, Instance and Temporary Variable |

# Rename

Renaming seems like a trivial refactoring however it can lead to many complications because this action can lead to involuntary changes of elements not related to the same name. The rename tool of Pharo can minimize these errors.

## When should we rename?

1. When the name is not descriptive enough.
2. The name of the class / method / variable does not match what it really is.
3. Something new was introduced that requires the existing code to have a new more specific name.
 
> This refactoring can be done for packages, classes, methods and variables.
>
>1. Select the `package / class / variable / method`.
>2. Press **Meta+R** or from the menu, select **Rename** (**Rename class** for a class in Pharo 15, **Rename temp** for a temporary variable).
>3. Fill the input of the dialog with the new name and press **Ok** button.

[![Pharo - Rename refactoring](https://img.youtube.com/vi/tHdt11WDq2o/0.jpg)](https://www.youtube.com/watch?v=tHdt11WDq2o)

# Extract

The extraction tools of Pharo allow developers to reshape their code when they have duplicate code or when they want to change the design.

Pharo can perform this refactoring to extract methods and extract temporary variables.

## Extract temporary variable

#### Before
```Smalltalk
Example >> method
	| a b c |
	a := 1.
	b := a + list size.
	c := b + list size.
```
#### After
Selecting `list size` on source code
```Smalltalk
Example >> method
	| a b c d |
	a := 1.
	d := list size.
	b := a + d.
	c := b + d.
```

>1. Select the section of `source code` you want to convert in temporary variable.
>2. Press **Meta+T** or from the menu, select **Source code**.
>3. Select **Extract temp** option.
>4. Fill the dialog's input with the name of the variable and press **Ok** button.

## Extract method

#### Before
```Smalltalk
Example >> method
	| a b c d |
	a := 1.
	b := 2.
	c := a + b.
	d := a + c.
```
#### After
Selecting `a + b` on source code and replacing all its occurrences
```Smalltalk
Example >> method
	| a b c d |
	a := 1.
	b := 2.
	c := self add: a to: b.
	d := self add: a to: c.

Example >> add: a to: b
	^ a + b
```

>1. Select the section of the `source code` you wish to extract.
>2. Press **Meta+T** or from the menu, select **Source code**.
>3. Select the option which extracts the method. Its name depends on the version, see below.
>4. Fill the input of the dialog with the name of the method and press **Ok** button.

=== "Pharo 13 and later"

    - **(Old refactor) Extract method with occurrences** also replaces the other occurrences of the code in the class, as in this example.
    - **(R) Extract method (no occurrences)**, or **Meta+E, Meta+M, Meta+T**, replaces only the selected code. In Pharo 13, its name is **(NewImplementation) Extract method**.

=== "Pharo 9 to 12"

    **Extract method** replaces the selected code and the other occurrences of this code in the class. Since Pharo 11, its shortcut is **Meta+E, Meta+M**.

[![Pharo - Extract refactoring](https://img.youtube.com/vi/LfyN3bo4b0A/0.jpg)](https://www.youtube.com/watch?v=LfyN3bo4b0A)

# Remove

Sometimes when the code is refactored, we can end up with code that is no longer used, or that should no longer be used. Therefore, it is necessary to eliminate all the unused code since it disturbs the developers who try to understand the source code.

>This refactoring can be done for packages, classes, methods and variables.
>
>1. Select the `package / class / variable / method`.
>2. Press **Meta+X** or from the menu, select **Remove**.

# Copy

Many times we want to change or add some functionalities to our code, but this entails major changes which makes it dangerous to do it on the original class. That is why it may be necessary to copy the classes to have a backup in case you want to reverse the changes.

=== "Pharo 13 and later"

    > 1. Select the `class`.
    > 2. From the menu, select **Refactorings** and then select **Duplicate class** option. In Pharo 15, you can also press **Meta+D**.

=== "Pharo 12"

    > 1. Select the `class`.
    > 2. Press **Meta+D** or from the menu, select **Duplicate**.

=== "Pharo 9 to 11"

    > 1. Select the `class`.
    > 2. Press **Meta+C** or from the menu, select **Copy**.

Since Pharo 11, you can also copy a whole package: select it and press **Meta+C**, or from the menu, select **Duplicate package** (**Copy all package** in Pharo 11 and 12).

[![Pharo - Copy class](https://img.youtube.com/vi/wgeVyFltKXY/0.jpg)](https://www.youtube.com/watch?v=wgeVyFltKXY)

# Move

Move allows you to move classes and methods from one package to another, and move methods to class / instance side or even move them to another class.

## Move to package

> ### Class
>
>1. Select `class or classes` that you want to move.
>2. Press **Meta+M, Meta+C** or from the menu, select **Refactorings** and then select **Move to package** option.
>3. Select the package and press **Ok** button

> ### Method
>
>1. Select the `method or methods` to be moved.
>2. Select **Refactorings** and then select **Move to package** option.
>3. Select the package and press **Ok** button.

## Move to class

>1. Select the `method or methods` to be moved.
>2. Select **Refactorings** and then select **Move to another class** option.
>3. Select the new class for method(s) and press **Ok** button.

## Move to class side

>1. Select the `method or methods` to be moved.
>2. Press **Meta+T, Meta+C** or from the menu, select **Refactorings** and then select **Move to class side** option.

## Move to instance side

>1. Select the `method or methods` to be moved.
>2. Press **Meta+T, Meta+I** or from the menu, select **Refactorings** and then select **Move to instance side** option.

# Inline

The inline refactoring is the reverse of the extract refactoring of a method or temporary variable.

## Inline temp

Inline temp replaces the uses of a redundant variable with the expression that initializes it.

#### Before
```Smalltalk
Example >> method
	| number b |
	number := anotherClass value.
	b := 3 + number.
```
#### After
Selecting `number` temp on source code
```Smalltalk
Example >> method
	| b |
	b := 3 + anotherClass value.
```

>1. Select the `temporary variable` in the source code.
>2. Press **Meta+T** or from the menu, select **Source code**.
>3. Select **Inline temp** option.

## Inline method

Inline method replaces the selected call to a method with the body of this method.

#### Before
```Smalltalk
Example >> method
	| a b c d |
	a := 1.
	b := 2.
	c := self add: a to: b.
	d := self add: a to: c.

Example >> add: a to: b
	^ a + b
```
#### After
Selecting `self add: a to: b` on source code
```Smalltalk
Example >> method
	| a b c d |
	a := 1.
	b := 2.
	c := a + b.
	d := self add: a to: c.
```

>1. Select the `call to method` in the source code.
>2. Press **Meta+T** or from the menu, select **Source code**.
>3. Select **Inline method** option.

## Inline senders

This refactoring replaces all the calls to the selected method inside its class by the body of its implementation. The method itself is then removed, if no other class uses it.

>1. Select the `method`.
>2. From the menu, select **Refactorings**.
>3. Select **Inline senders** option.

# Push up and Push down

## Push up method

Gets rid of duplicate code. If you need to make changes to a method, it’s better to do so in a single place than having to search for all duplicates of the method in subclasses; this refactoring technique can also be used if, for some reason, a subclass redefines a superclass method but performs what’s essentially the same work.

>1. Select the method
>2. Press **Meta+P, Meta+U** or from the menu, select **Refactorings** and then select **Pull up** option (**Push up** in Pharo 9 to 12).

[![Pharo - Pull up method](https://img.youtube.com/vi/nZiLNx4Y6tA/0.jpg)](https://www.youtube.com/watch?v=nZiLNx4Y6tA)

## Push down method

Improves class coherence. A method is located where you expect to see it. For example if you see that a method is needed by more than one subclass, but not all of them, it may be useful to create an intermediate subclass and move the method to it. This allows avoiding the code duplication that would result from pushing a method down to all subclasses.

>1. Select the method
>2. Press **Meta+P, Meta+D** or from the menu, select **Refactorings** and then select **Push down** option.

[![Pharo - Push down method](https://img.youtube.com/vi/F_JjZfZzCqY/0.jpg)](https://www.youtube.com/watch?v=F_JjZfZzCqY)

In the same way as for the methods, you can perform the push up and push down refactorings on the instance variables.

## Push up variable

>1. Select the `variable`.
>2. From the menu, select **Push up** option.

## Push down variable

>1. Select the `variable`.
>2. From the menu, select **Push down** option.

# Replace

## Replace senders

Replace senders helps us to change the senders of the selected method to the name of another method that we want, considering that the method with which we replace it must have the same number of arguments as the original.

>1. Select the `method`.
>2. From the menu, select **Refactorings**.
>3. Select **Replace senders** option.

[![Pharo - Replace senders](https://img.youtube.com/vi/CJjZYugsqZg/0.jpg)](https://www.youtube.com/watch?v=CJjZYugsqZg)

## Find and Replace method

Find and replace helps us when we have duplicate code. We select a method, and the refactoring looks for the occurrences of its body in a range of methods that we choose, to replace them with a call to this method.

#### Before
```Smalltalk
Example >> textInputOn: html withName: aString andSymbol: aSymbol
	html text: aString.
	html textInput on: aSymbol of: self contact.
	html break

Example >> renderContentOn: html
	html form: [
		html text: 'Name:'.
		html textInput on: #name of: self contact.
		html break.
		html text: 'Email address:'.
		html textInput on: #emailAddress of: self contact.
		html break.
		html text: 'Example:'.
		html textInput on: #example of: self contact.
		html break ]
```
#### After
```Smalltalk
Example >> textInputOn: html withName: aString andSymbol: aSymbol
	html text: aString.
	html textInput on: aSymbol of: self contact.
	html break

Example >> renderContentOn: html
	html form: [
		self textInputOn: html withName: 'Name:' andSymbol: #name.
		self textInputOn: html withName: 'Email address:' andSymbol: #emailAddress.
		self textInputOn: html withName: 'Example:' andSymbol: #example ]
```

>1. Select the `method`.
>2. From the menu, select **Refactorings**.
>3. Select **Find and replace** option.

[![Pharo - Find and replace method](https://img.youtube.com/vi/yxOn3tdh1wU/0.jpg)](https://www.youtube.com/watch?v=yxOn3tdh1wU)

# Other refactorings

## Generate accessors

This refactoring generates the getters and setters of the instance variables. It can be used from the class and from the variables.

#### Before
```Smalltalk
Object << #Example
	slots: { #a };
	package: 'Refactoring-Example'
```
#### After
```Smalltalk
Object << #Example
	slots: { #a };
	package: 'Refactoring-Example'

Example >> a
	^ a

Example >> a: anObject
	a := anObject
```

>### Class
>
>1. Select the `class` for which you want to generate accessors.
>2. Press **Meta+G, Meta+A** or from the menu, select **Generate accessors** option.

>### Variables
>
>1. Select the `variable(s)` for which you want to generate accessors.
>2. From the menu, select **Generate accessors** option.

[![Pharo - Generate accessors](https://img.youtube.com/vi/LMnv8HDNE-4/0.jpg)](https://www.youtube.com/watch?v=LMnv8HDNE-4)

## New subclass

Generate a new subclass of a class. 

#### Before
```Smalltalk
Object << #MyA
	package: 'Refactoring-Example'

MyA << #MyB
	package: 'Refactoring-Example'
```
#### After
Selecting the `MyA` class
```Smalltalk
Object << #MyA
	package: 'Refactoring-Example'

MyA << #MyB
	package: 'Refactoring-Example'

MyA << #MyC
	package: 'Refactoring-Example'
```

=== "Pharo 14 and later"

    > 1. Select the `class`.
    > 2. From the menu, select **New class**.
    > 3. In the class definition of the dialog, replace the superclass and the name of the class.

=== "Pharo 9 to 13"

    > 1. Select the `class`.
    > 2. From the menu, select **Refactorings** and then select **New subclass** option.
    > 3. Fill the dialog's input with the new class's name.

[![Pharo - New subclass](https://img.youtube.com/vi/PLqO6s46p_o/0.jpg)](https://www.youtube.com/watch?v=PLqO6s46p_o)

## Insert subclass

Generate a new subclass of a class between the class and its subclasses. This refactoring is useful when we have to specialize some classes.

#### Before
```Smalltalk
Object << #MyA
	package: 'Refactoring-Example'

MyA << #MyB
	package: 'Refactoring-Example'
```
#### After
Selecting the `MyA` class
```Smalltalk
Object << #MyA
	package: 'Refactoring-Example'

MyA << #MyC
	package: 'Refactoring-Example'

MyC << #MyB
	package: 'Refactoring-Example'
```

>1. Select `class`.
>2. From the menu, select **Refactorings** and then select **Insert subclass** option.
>3. Fill the dialog's input with the new class's name.

[![Pharo - Insert subclass](https://img.youtube.com/vi/vflwFbwY58A/0.jpg)](https://www.youtube.com/watch?v=vflwFbwY58A)

## Insert superclass

Generate a new superclass of a class between the class and its superclass. This refactoring is useful when we must generalize to avoid the redundancy of the classes.

#### Before
```Smalltalk
Object << #MyA
	package: 'Refactoring-Example'

MyA << #MyB
	package: 'Refactoring-Example'
```
#### After
Selecting the `MyB` class
```Smalltalk
Object << #MyA
	package: 'Refactoring-Example'

MyA << #MyC
	package: 'Refactoring-Example'

MyC << #MyB
	package: 'Refactoring-Example'
```

>1. Select `class`.
>2. From the menu, select **Refactorings** and then select **Insert superclass** option.
>3. Fill the dialog's input with the new class's name.

[![Pharo - Insert superclass](https://img.youtube.com/vi/b1wpkuxYwHc/0.jpg)](https://www.youtube.com/watch?v=b1wpkuxYwHc)

## Jump to test class

This seems trivial, but this command offers us a shortcut to go to the test class of a class, or to create it if it does not exist. Since Pharo 12, Pharo asks for a confirmation before creating it.

>1. Select `class`.
>2. Press **Meta+G, Meta+J** or from the menu, select **Jump to test class**.

[![Pharo - Jump to test class](https://img.youtube.com/vi/IC6MawvjzwE/0.jpg)](https://www.youtube.com/watch?v=IC6MawvjzwE)


## Abstract instance variables

This refactoring generates the accessor methods if they do not exist, and replaces every direct access to the instance variables with the accessor methods.

#### Before
```Smalltalk
Object << #MyA
	slots: { #a };
	package: 'Refactoring-Example'

MyA >> method
	| result |
	a := self initializeVariable.
	result := a value.
```
#### After
Selecting the `MyA` class or its `a` variable
```Smalltalk
Object << #MyA
	slots: { #a };
	package: 'Refactoring-Example'

MyA >> a
	^ a

MyA >> a: anObject
	a := anObject

MyA >> method
	| result |
	self a: self initializeVariable.
	result := self a value.
```

>### Class
>
>1. Select the `class`, to abstract all its instance variables.
>2. Press **Meta+A, Meta+A** or from the menu, select **Abstract instance variables** option.

>### Variables (Pharo 11 and later)
>
>1. Select the `variable`.
>2. From the menu, select **Abstract accessors** option.

[![Pharo - Abstract instance variables](https://img.youtube.com/vi/cRBICE66v7g/0.jpg)](https://www.youtube.com/watch?v=cRBICE66v7g)

# References
[1] Martin Fowler, [Refactoring - Improving the Design of Existing Code](https://refactoring.com/)
