# Traits


## Description

Traits are pure units of behavior that can be composed to form classes or other traits. The trait composition mechanism is an alternative to multiple or mixin inheritance in which the composer has full control over the trait composition. It enables more reuse than single inheritance without introducing the drawbacks of multiple or mixin inheritance.

Since Pharo 7, Traits are modular and not tied to the Kernel. So it would be possible to have multiple implementations.

## Create and use a new Trait

Creation of a new Trait is close to the creation of a new class.
The syntax of the definitions depends on your version of Pharo: since Pharo 12 the system browser uses the *fluid* syntax, based on the message `<<`. The older syntax is deprecated in Pharo 12 and removed in Pharo 13.

=== "Pharo 12 and later"

    ```Smalltalk
    Trait << #TNameOfMyTrait
    	package: 'MyPackage'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Trait named: #TNameOfMyTrait
    	uses: {}
    	package: 'MyPackage'
    ```

This will create a new Trait called `TNameOfMyTrait` stored in `MyPackage`.

> With the fluid syntax, the system browser creates the class or the trait when you accept the definition. In a script or in the playground, you need to send `install` to the result: `(Trait << #TNameOfMyTrait package: 'MyPackage') install`.

Concrete example:

=== "Pharo 12 and later"

    ```Smalltalk
    Trait << #EpTEventVisitor
    	traits: {EpTCodeChangeVisitor};
    	tag: 'Visitors';
    	package: 'Epicea'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Trait named: #EpTEventVisitor
    	uses: EpTCodeChangeVisitor
    	package: 'Epicea-Visitors'
    ```

> Calypso provides a menu entry to create traits. To access it, select a package, right-click on the classes list (with no class or trait selected) and select "New trait".

Then you add a new method to the Trait, just as you would implement a method in a class. All classes using this trait will be able to use methods created in the Traits except for the methods overridden by the class.

To use your Trait you just need to declare it in the class definition, as parameter of `#traits:` (`#uses:` in the older syntax).

=== "Pharo 12 and later"

    ```Smalltalk
    MySuperClass << #MyClass
    	traits: {TNameOfMyTrait};
    	slots: {};
    	package: 'MyPackage'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    MySuperClass subclass: #MyClass
    	uses: TNameOfMyTrait
    	slots: {  }
    	classVariables: {  }
    	package: 'MyPackage'
    ```

Concrete example:

=== "Pharo 12 and later"

    ```Smalltalk
    EpLogBrowserOperationVisitor << #EpInverseVisitor
    	traits: {EpTCodeChangeVisitor};
    	slots: {};
    	tag: 'Visitors';
    	package: 'NewTools-Epicea'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    EpLogBrowserOperationVisitor subclass: #EpInverseVisitor
    	uses: EpTCodeChangeVisitor
    	slots: {  }
    	classVariables: {  }
    	package: 'EpiceaBrowsers-Visitors'
    ```

You can also use multiple Traits with your class with the `#+` message.

=== "Pharo 12 and later"

    ```Smalltalk
    MySuperClass << #MyClass
    	traits: {TNameOfMyTrait + TNameOfMySecondTrait};
    	slots: {};
    	package: 'MyPackage'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    MySuperClass subclass: #MyClass
    	uses: TNameOfMyTrait + TNameOfMySecondTrait
    	slots: {  }
    	classVariables: {  }
    	package: 'MyPackage'
    ```

## Abstract methods

We might need to call a method for which the implementation will be specific to the class using the trait. To manage this case, a Trait can hold methods that explicitly declare that the user should define them. These methods contain a call to the `#explicitRequirement` message.

```Smalltalk
TMyTrait>>addButton: aButton
	self buttons add: aButton
```

```Smalltalk
TMyTrait>>buttons
	^ self explicitRequirement
```

> Some Pharo developers create Traits with all their methods calling `#explicitRequirement` message. Doing this kind of simulates an interface (as Java's interfaces). Users of one of these traits thus declare that they support the interface it defines and override all methods defined by the trait.

> In Pharo 13, `#explicitRequirement` is deprecated and signals a deprecation when it is executed. Pharo 14 removed this deprecation, but the message might still be removed in the future (see [this issue](https://github.com/pharo-project/pharo/issues/15507)).

## Stateful traits

Since Pharo 7, it is possible to add instance variables or a slot to Traits. This will make your trait a stateful trait.

Examples:

=== "Pharo 12 and later"

    ```Smalltalk
    Trait << #SpTAlignable
    	slots: { #vAlign . #hAlign };
    	tag: 'Base';
    	package: 'Spec2-Layout'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Trait named: #SpTAlignable
    	uses: {}
    	slots: { #vAlign. #hAlign }
    	package: 'Spec2-Layout-Base'
    ```

Another example, with a slot that holds a relation:

=== "Pharo 12 and later"

    ```Smalltalk
    Trait << #FamixTWithEnumValues
    	slots: { #enumValues => FMMany type: #FamixTEnumValue opposite: #parentEnum };
    	tag: 'Enum';
    	package: 'Famix-Traits'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Trait named: #FamixTWithEnumValues
    	uses: {}
    	slots: { #enumValues => FMMany type: #FamixTEnumValue opposite: #parentEnum }
    	package: 'Famix-Traits-Enum'
    ```

## Traits initialization

Traits do not include a way to initialize classes using them. It relies on conventions.

One way to manage this might be to implement a method named `initializeTMyTraitName` on each trait needing an initialization and to call all those methods in the class using them.

In case of trait composition (See [Trait composition](#trait-composition)), a trait composed of other traits can also implement an initialize method calling the ones of the Traits it includes.

## Customize method received from a Trait
When a class uses a trait, it is possible for it to reject or alias some methods.

### Reject some methods received from the trait
In some cases it is needed to reject a method of a Trait. It can be achieved using the `#-` message.

=== "Pharo 12 and later"

    ```Smalltalk
    TestCase << #StackTest
    	traits: {TEmptyTest - {#testIfNotEmptyifEmpty. #testIfEmpty. #testNotEmpty} + (TCloneTest - {#testCopyNonEmpty})};
    	slots: { #empty . #nonEmpty };
    	tag: 'Base';
    	package: 'Collections-Stack-Tests'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    TestCase subclass: #StackTest
    	uses: TEmptyTest - {#testIfNotEmptyifEmpty. #testIfEmpty. #testNotEmpty} + (TCloneTest - {#testCopyNonEmpty})
    	slots: { #empty. #nonEmpty }
    	classVariables: {  }
    	package: 'Collections-Stack-Tests-Base'
    ```

### Alias some methods received from the trait
It is possible to alias some methods received from a trait. If, for example you alias `#aliasedMethod` with `#methodAlias` as shown below, your class will hold both `#methodAlias` and `#aliasedMethod`.

=== "Pharo 12 and later"

    ```Smalltalk
    Object << #MyObjectUsingTraitByAliasingMethod
    	traits: {TTraitToBeUsed @ { #methodAlias -> #aliasedMethod }};
    	slots: {};
    	package: 'TestTraitAliasing'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Object subclass: #MyObjectUsingTraitByAliasingMethod
    	uses: TTraitToBeUsed @ { #methodAlias -> #aliasedMethod }
    	slots: {  }
    	classVariables: {  }
    	package: 'TestTraitAliasing'
    ```

Here is a simple example. Consider a situation when a trait `TLocated` implements a method `moveTo:` that defines the movement of an object to a given cell. The user of this trait needs to implement the post-movement operation. Usually, this would be done by overriding the `moveTo:` method and calling `super moveTo: aCell` in the first line of the new implementation. However, the super calls can not be used with traits as they install methods directly into the code of their users. The simple workaround would be to create an alias `basicMoveTo:` for the trait method and then call it from the new `moveTo:` method implemented by the user class:

```Smalltalk
TLocated >> moveTo: aCell
	"Define the movement"
```

=== "Pharo 12 and later"

    ```Smalltalk
    Object << #Antelope
    	traits: {TLocated @ { #basicMoveTo: -> #moveTo: }};
    	package: 'MyPackage'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Object subclass: #Antelope
    	uses: TLocated @ { #basicMoveTo: -> #moveTo: }
    	slots: {  }
    	classVariables: {  }
    	package: 'MyPackage'
    ```

```Smalltalk
Antelope >> moveTo: aCell
	self basicMoveTo: aCell.
	"Do some post-movement actions"
```

## Customize instance variables received from a (stateful) Trait
When a class uses a trait, it is possible for it to reject or rename some instance variables.

### Reject some instance variables received from the trait
In some cases it is needed to reject an instance variable of a Trait. It can be achieved using the `#--` message. It works similarly to the rejection of methods explained in the previous section.

=== "Pharo 12 and later"

    ```Smalltalk
    Object << #MyObjectUsingTraitByRejectingInstVar
    	traits: {TTraitToBeUsed -- #instVarNameToRemove};
    	slots: {};
    	package: 'TestTraitAliasing'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Object subclass: #MyObjectUsingTraitByRejectingInstVar
    	uses: TTraitToBeUsed -- #instVarNameToRemove
    	slots: {  }
    	classVariables: {  }
    	package: 'TestTraitAliasing'
    ```

### Alias some instance variables received from the trait
It is possible to give another name to some instance variables received from a trait, using the `#@@` message. Its parameter associates the old names with the new ones.
Unlike the alias of a method, it replaces the name: in the example below, your class will hold `#instVarAlias` but not `#aliasedInstVar`. The methods received from the trait are adapted to use the new name.

=== "Pharo 12 and later"

    ```Smalltalk
    Object << #MyObjectUsingTraitByAliasingInstVar
    	traits: {TTraitToBeUsed @@ { #aliasedInstVar -> #instVarAlias }};
    	slots: {};
    	package: 'TestTraitAliasing'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Object subclass: #MyObjectUsingTraitByAliasingInstVar
    	uses: TTraitToBeUsed @@ { #aliasedInstVar -> #instVarAlias }
    	slots: {  }
    	classVariables: {  }
    	package: 'TestTraitAliasing'
    ```

## Trait composition

Traits are composable, this means that you can have Traits using other traits. It is done in the same way as for a class using a Trait:

=== "Pharo 12 and later"

    ```Smalltalk
    Trait << #TMyComposedTrait
    	traits: {TMyFirstTrait + TMySecondTrait};
    	package: 'MyPackage'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Trait named: #TMyComposedTrait
    	uses: TMyFirstTrait + TMySecondTrait
    	package: 'MyPackage'
    ```

## Conflicts

Two kinds of *conflicts* can happen with methods implemented on Traits.

1. A method is present on a used Trait, but the class using this Trait also implements this method. In that case, the method lookup will select the method from the class. It is equivalent to overriding a method.

2. Two traits implementing the same method are used. In that case, the method is replaced by a call to `traitConflict`, which raises an error when the method is executed.

In the first case, a method alias gives access to the method of the trait. In the second case, you can also remove the conflicting method from one of the traits:

=== "Pharo 12 and later"

    ```Smalltalk
    Object << #MyObjectUsingTraitByAliasingMethod
    	traits: {TTraitToBeUsed @ { #methodAlias -> #conflictingMethod } - { #conflictingMethod } + TSecondTrait};
    	slots: {};
    	package: 'TestTraitAliasing'
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    Object subclass: #MyObjectUsingTraitByAliasingMethod
    	uses: TTraitToBeUsed @ { #methodAlias -> #conflictingMethod } - { #conflictingMethod } + TSecondTrait
    	slots: {  }
    	classVariables: {  }
    	package: 'TestTraitAliasing'
    ```

Another way to solve case 2. is to implement a method on the class using the trait in order to choose the behavior wanted.
