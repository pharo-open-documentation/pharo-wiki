# Pharo vocabulary
The Pharo community uses specific vocabulary to designate object oriented concepts, Pharo concepts and Pharo tools.

This page aims to provide disambiguation for the words belonging to this vocabulary.

## $a 
The character a. In Pharo, strings are composed of characters, and a character starts with a $. For unprintable characters such as tab, just send the message to the class e.g., `Character tab`.

## Binary message
A binary message is a [message](#message) composed of special character(s) where two objects are involved (the [receiver](#receiver) and one argument), which is the reason it is called binary. This is mostly used for arithmetic, comparison, and logical operations. For example, `+` is a binary message involving the receiver and the argument in parameter.

## Baseline
A *baseline* is a class, subclass of `BaselineOf`, that describes the packages and the dependencies of a project in order to load it with Metacello.
A page dedicated to baselines is available [here](Baselines.md).

## Bootstrap
According to [wikipedia](https://en.wikipedia.org/wiki/Bootstrapping),

> "Bootstrapping usually refers to a self-starting process that is supposed to proceed without external input."

In the case of Pharo, [images](#image) are bootstrapped from the sources. Anyone can download the sources and [create their own custom Pharo image](https://github.com/carolahp/pharo/tree/candle). The Pharo [continuous integration server](https://ci.inria.fr/pharo-ci-jenkins2/job/Test%20pending%20pull%20request%20and%20branch%20Pipeline/) launches the bootstrap process each time a pull-request is merged into [pharo repository](https://github.com/pharo-project/pharo).
This seems to be a natural process but one has to know that before Pharo 7.0, images were not bootstrapped. This means that each version of Pharo was in fact a copy of the previous image with some additional changes.

## Browser
The browser is the tool for browsing and editing packages, classes and methods. The browser of Pharo is called *Calypso*. It can be opened from the menu `Browse > System Browser`.

## Calypso
See [browser](#browser).

## Candidates
In the context of a method-call the candidates are the potential classes in the system that can receive the call. This list is computed from a static analysis of the source code.

## Changes (file)
The changes file logs all source code modifications (especially all the changes you did while programming) since the [sources file](#sources-file) was generated. This facilitates a per-method history for diffs or reverting. It means that even if you did not manage to save the image file on a crash or you just forgot to, you can recover your changes from this file. A changes file is always coupled with an image file. They work as a pair.

> Note: Pharo also logs the changes with [Epicea](#epicea), which is easier to use to recover lost code. The long term goal of Epicea is to replace the changes file, but this objective has not been reached yet.

## Class-side
The class-side of a class refers to its meta-class. This meta-class contains methods that can be sent to the class directly.
For example, `#x:y:` method (which creates an instance of `Point` with arbitrary x and y coordinates) is held by the meta-class of `Point`.

In Pharo, both `Class` and `Metaclass` understand `#classSide` method.
For example:

```Smalltalk
Point classSide. "Point class"
Point class classSide. "Point class"
Point includesSelector: #x:y:. "false"
Point class includesSelector: #x:y:. "true"
```

The best way to understand what the class-side is, is to have a look at `#classSide` methods implementations:

```Smalltalk
Class>>#classSide
	^ self class
```

```Smalltalk
Metaclass>>#classSide
  ^ self
```

## Cog
Cog is the name of the [virtual machine](#virtual-machine) used by Pharo.
It is also used by other programming languages such as [Squeak](#squeak), Newspeak and Cuis.

## Context
A *Context* represents a program execution. It will store, for example, the `CompiledMethod` being currently executed, the receiver and arguments of the message that invoked this `CompiledMethod`, the temporary variables, the stack of calls until the moment of the execution, ...
In Pharo, you can use the keyword `thisContext` to interact with the current context of your code. It will return the `Context` object at the moment of the execution. This object is different on each method call.

## Configuration
A *configuration* is a class, subclass of `ConfigurationOf`, that describes a project stored in [Monticello](#monticello) repositories. It is the ancestor of the [baseline](#baseline). Configurations cannot be loaded anymore since Pharo 12.

## Debugger
The *Debugger* is a tool opened by the system when an exception is raised and never got caught. This tool allows the developer to interact with the execution [context](#context) that raised the error and its previous contexts. It lets the users inspect the objects present in this context and update the code to fix the bug using the execution information as help.

## Dispatch
Dispatch is a technique used in object-oriented programming to delegate behavior using [polymorphism](#polymorphism). The goal is to define a concept that will change depending on the context. For example we can have an application with commands. When we need to execute the commands, instead of creating a switch/case, each object will implement its own behaviour on a method of the same name and we just need to call this method. 

## DNU
See [DoesNotUnderstand](#doesnotunderstand).

## DoesNotUnderstand
This name is used to describe the error that arises when a [message](#message) is sent to an object but the object does not understand it. It also happens that people use the "DNU" shortcut.

## Epicea
*Epicea* is the system that logs the changes made in an [image](#image), such as the modifications of classes and methods and the evaluations of code. The logs are kept outside of the image, so they can be used to recover the code lost in a crash. They can be browsed from the menu `Sources > Code Changes`.

## GTools
*GTools* (or Glamorous Toolkit) is the name of the previous development tools of Pharo: the GT inspector, playground, debugger and spotter. They have been replaced by tools written with [Spec](#spec) and were removed in Pharo 10. Glamorous Toolkit is now a separate project.

## Iceberg
*Iceberg* is the git client integrated in Pharo. It is a set of tools that allows one to handle git repositories directly from a Pharo image. Iceberg is the default repository manager for Pharo, allowing for smoother and faster integration of contributions, as well as better branch and version management. It can be opened from the menu `Browse > Git Repositories Browser` (`Browse > Iceberg` in Pharo 9 and 10).

## Image
A Pharo image is a snapshot of Pharo memory at any given moment.
This is the file where all objects are stored and as such, it is a cross-platform format.
An image file contains the live state of all objects of the system (including classes and compiled methods, since they are objects too) at a given point.
It can be seen as a virtual object container.

## Implementors
For a given selector in the system, implementors are classes that have a method with this selector (they implement the selector). For example the implementors of the method `#banana` are all the classes containing a method named `#banana`.

## Inspector
The *Inspector* is a Pharo tool which allows one to inspect objects, see their current state, interact with them and display specific information depending on the object. It offers multiple views and the navigation goes from left to right: selecting an element opens another pane on it to the right. One particular feature is that you can enter code under the view, and *Do it and go* opens another pane on the result.
More information is available [here](Inspector.md).

## Instance
An instance is a concrete realisation of a class.
One can send [messages](#message) to an instance.
These messages correspond to methods defined by the class related to the instance.
All instances of a class share the behaviour (methods) and structure ([slots](#slot)) defined by the class but two instances can hold different data in their [slots](#slot).

## Instance-side
The instance-side of a meta-class refers to its class. This class contains methods that can be sent to its instances.
For example, `#x` method (which returns the x coordinate of a point) is held by the class `Point`.

In Pharo, both `Class` and `Metaclass` understand `#instanceSide` method.
For example:

```Smalltalk
Point instanceSide. "Point"
Point class instanceSide. "Point"
Point includesSelector: #x. "true"
Point class includesSelector: #x. "false"
```

The best way to understand what the instance-side is, is to have a look at `#instanceSide` methods implementations:

```Smalltalk
Class>>#instanceSide
	^ self
```

```Smalltalk
Metaclass>>#instanceSide
  ^ self soleInstance
```

## Instance variable
See [slot](#slot).

## Keyword message
A keyword message is a [message](#message) where two or more objects are involved (the [receiver](#receiver) and the arguments). A message is composed of alphanumeric characters. The arguments are injected inside the message selector and must be preceded by a colon (`:`). For example, `between:and:` is a keyword message with a receiver and two arguments. It can be used like this: `13 between: 12 and: 14`.

## Late binding
*Late binding* (or *dynamic binding*) is a general mechanism in which methods or functions called are [looked up](#lookup) at run-time. This mechanism is the opposite of *early binding* that does the lookup at compilation-time and fixes all types of variables during that time.
More concretely, it means that in Pharo, when you send a [message](#message) to an object, the lookup of the method to execute is performed and then the method found by the lookup is executed. This simplifies the use of reflectivity since the user can invoke new methods without recompiling the whole application.

## Lookup
Method lookup is the name of the technique Pharo uses to find the method to execute when an object receives a [message](#message). It proceeds as follows: When a message is sent, methods in the [receiver](#receiver)'s class are searched for a matching method. If no match is found, the superclass is searched, and so on up the class chain. In the end, if no method is found, the object calls the method [`#doesNotUnderstand:`](#doesnotunderstand) with the message as a parameter.

## Message
A message represents an interaction between two objects.
A [sender](#sender) sends a message to a [receiver](#receiver) which will start a [lookup](#lookup).
A message is composed of two elements: the selector, which is the name of the method to lookup, and argument values which are the values of each argument of the method to execute once found by the lookup.
Three kinds of messages exists: [unary messages](#unary-message), [binary messages](#binary-message) and [keyword messages](#keyword-message).

## Message-send
A *message-send* is the action of sending a [message](#message) to a [receiver](#receiver). In the code of a method, it is the expression which does it. For example, `3 factorial` is a message-send.

## Monticello
*Monticello* is a distributed versioning system for [Squeak](#squeak) and Pharo code. It was the main versioning system until Pharo 6. It has been replaced by [Iceberg](#iceberg), and the Monticello browser was removed in Pharo 12. A part of Monticello is still in the system because Iceberg and Metacello use it.

## Object
The word object is used to refer to a particular [instance](#instance) of a class. "Object" and "instance" words are synonyms.

## Playground
The playground (or workspace) designates a code editor allowing one to run Smalltalk code that is not contained in a method.
This tool is useful to run small scripts that can be thrown after the execution.
If one needs to write a script that needs to be kept for a long time, it is better to write it as a class-side method with the `<script>` pragma.
More information is available [here](Playground.md).

## Polymorphism
Two objects are polymorphic when they understand the same [messages](#message), each one with its own implementation. The sender does not need to know the class of the [receiver](#receiver). For example, blocks and symbols are polymorphic on `#value:`. In Pharo, polymorphic objects do not need a common superclass.

## Pragma
Pragmas are annotations on methods. They are used to attach additional properties to the methods to make those methods easily collectable through reflectivity and to ease the creation of special handlings.
A page dedicated to pragmas is available [here](Pragmas.md).

## Primitive
A primitive is a method whose behavior is not written in Smalltalk but implemented by the [virtual machine](#virtual-machine). From the inside of the image, those methods contain a `<primitive:>` pragma.

Some methods holding this primitive pragma also contain source code written in Smalltalk. For these methods, the primitive is tried first, and if it fails or is not provided by the VM, Pharo falls back to the Smalltalk implementation.

## Protocol
In Pharo, each method belongs to a protocol. A protocol has a name and allows one to group methods that are related. For example, the protocol `accessing` is widely used in the system to hold accessor and mutator methods. Since Pharo 12, a protocol is a real object: `aMethod protocol` answers a `Protocol` instead of a symbol, and `aMethod protocolName` answers its name.

## Receiver
The receiver of a [message](#message) send is the instance of a class implementing the method corresponding to the message sent receiving this message.

## Selector
A selector corresponds to the signature of a method in the system. Since Pharo is not statically typed, the selector of a method is simply a `Symbol`. On a `CompiledMethod`, it is possible to send the `#selector` message to retrieve this Symbol.

## Self
Self is the [receiver](#receiver) of a [message](#message) an object sends to itself. This means that the [lookup](#lookup) will start in the class of the object and, if the method is not found, it will proceed with its superclass.

## Sender
The sender of a [message](#message) is the object that will send a message to another object. In case the [receiver](#receiver) of a message is [self](#self), then the sender is equal to the receiver.

## Senders
For a given selector in the system, senders are the methods sending a message with this selector. For example, the senders of the method `#banana` are all the methods sending the message `#banana` in their code.

## Sista
Sista is the name of a [virtual machine](#virtual-machine) with adaptive optimisations such as speculative inlining (meaning that the Virtual machine tries to guess the type of receiver and the arguments. Based on this, it heavily optimises the code at runtime, in case of a wrong guess it de-optimises the code). It showed better performance but is not production-ready, and it is not the virtual machine of Pharo. However, the compiler of Pharo generates the set of bytecodes designed for it, called SistaV1.

## Slang
The term "Slang" refers to a subset of the Smalltalk language that can be translated to C (or another language, such as JavaScript). It is mainly used to develop the [Cog](#cog) virtual machine. It allows one to develop the virtual machine using Pharo tools and generates C.

## Slot
Instance variables are reified in Pharo, which means they are real objects that can be manipulated just like any other object.
Because of that, the name *slot* has been given to the general concept of an instance variable in Pharo.
In practice, most of the slots in classes of the system are `InstanceVariableSlot`.
One can create a new kind of slot by subclassing `Slot` class (see [this blog post](https://medium.com/@juliendelplanque/typed-slots-for-pharo-98ba5d5aafbe) as an example).

## Smalltalk
Smalltalk is an object-oriented, dynamically typed reflective programming language with multiple implementations. Some implementations include [Squeak](#squeak), VisualWorks, Gemstone, VA Smalltalk and many others. Pharo started as an implementation of Smalltalk and is still very close to it.

## Sources (file)
The sources file contains source code of Pharo. Sources file is important because the image file format stores only objects including compiled methods and their bytecode and not their source code. Originally, a new sources file was generated once per major release of Pharo. Now, Pharo changed its production mechanism to be [bootstrapped](#bootstrap) and generates a new sources file for each Pharo image produced.

## Spec
*Spec* is the framework used to build the user interfaces of the tools of Pharo. The current version is Spec 2, whose classes start with `Sp`, such as `SpPresenter`. Spec 1, whose main class was `ComposablePresenter`, was removed in Pharo 10.

## Spur
Spur is the name of the current object representation in memory of Pharo used by the [virtual machine](#virtual-machine). This representation was introduced in Pharo 5 to improve performance (by 30% compared to the previous implementation) and prepare Pharo to run in 64 bits.

## Squeak
Squeak is a dialect of [Smalltalk](#smalltalk). Pharo started as a fork of Squeak. Their [virtual machines](#virtual-machine) have the same origin, but Pharo now maintains [its own version](https://github.com/pharo-project/pharo-vm).

## Super
Super is the [receiver](#receiver) of a [message](#message) an object sends to itself but, contrary to [self](#self), the method lookup will start in the superclass of the class that defines the method containing `super`. Super is a unique way for the class to add behavior to the inherited methods and not just replace them.

## Tonel
*Tonel* is the file format used by [Iceberg](#iceberg) to save the code. Each package is a folder, and each class is a file with the extension `.st`.

## Traits
Traits are pure units of behavior that can be composed to form classes or other traits. The trait composition mechanism is an alternative to multiple or mixin inheritance in which the composer has full control over the trait composition. It enables more reuse than single inheritance without introducing the drawbacks of multiple or mixin inheritance.
A page dedicated to traits is available [here](Traits.md).

## Unary message
A unary message is a [message](#message) where only the [receiver](#receiver) of the message will be required, which is the reason it is called unary. This means that the message will have no argument. For example, `#factorial` is a unary message that will only require the number receiving the message.

## VM
See [virtual machine](#virtual-machine).

## Virtual Machine
The virtual machine of Pharo is the execution engine. It takes Pharo bytecode that is generated each time the user compiles a piece of code, converts it to machine code and executes it. The VM is different for each platform running Pharo (Windows, macOS, Linux, ARM, 32/64 bits) and allows the other part of Pharo to be platform independent.

## Workspace
Workspace is the previous name of the [Playground](#playground).
