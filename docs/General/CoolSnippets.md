# Cool Snippets

This file contains snippets of code that can be useful sometimes.


## Download a file with a progress bar

```Smalltalk
| outputFileName url |
outputFileName := './pharoLogo.png'.
outputFileName asFileReference ensureDelete.
url := 'https://files.pharo.org/media/logo/logo-flat.png' asZnUrl.
[ :bar | 
	bar title: 'Download: ' , url asString , ' to ' , outputFileName.
	[ ZnClient new
		url: url;
		signalProgress: true;
		downloadTo: outputFileName ]
		on: HTTPProgress
		do: [ :progress | 
			progress isEmpty ifFalse: [ bar current: progress percentage ].
			progress resume ] ] asJob run
```

## Bench and profile a project from the tests

```Smalltalk
testSuite := TestSuite new.
Smalltalk packages
	select: [ :package | package name beginsWith: 'Spec' ]
	thenDo: [ :package |
		package classes
			select: [ :class | (class inheritsFrom: TestCase) and: [ class isAbstract not ] ]
			thenDo: [ :class | class addToSuiteFromSelectors: testSuite ] ].

"Bench the test suite"
[ testSuite run ] bench.

"Profile the test suite"
TimeProfiler spyOn: [ testSuite run ]
```

## Automatic transformation of Pharo's methods source code
During software maintenance, being able to transform source code automatically can be handy. It can be done easily in Pharo using the built-in code rewriting engine.

For example, let's say that we want to replace the occurrences of the `#symbolToReplace` symbol with occurrences of `#replacedSymbol` in the following method:

```Smalltalk
ExampleCodeTransformation>>#methodToTransform
	1 + 1 = 2
		ifTrue: [ ^ #symbolToReplace ].

	^ #symbolToReplace , #symbolNotToReplace
```

It can be done easily using the following code snippet:

```Smalltalk
compiledMethod := ExampleCodeTransformation >> #methodToTransform.

"We replace each occurrence of the first expression by the second one."
rewriter := OCParseTreeRewriter new
	replace: '#symbolToReplace' with: '#replacedSymbol';
	yourself.

"#executeTree: answers true if something was replaced. In this case we recompile the method with the transformed source code."
(rewriter executeTree: compiledMethod parseTree) ifTrue: [ ExampleCodeTransformation compile: rewriter tree formattedCode ]
```

> This is the code for Pharo 13 and later. In Pharo 9 to 12, replace `OCParseTreeRewriter` by `RBParseTreeRewriter`.

## Browse all available icons
The following code snippet opens an inspector in which the 'Icons' tab lets you browse all the icons available in the image.

```Smalltalk
Smalltalk ui icons inspect
```

To get a specific icon, use the `#iconNamed:` method as follows:

```Smalltalk
Smalltalk ui icons iconNamed: #arrowUp
```

## Rename methods programatically

In this section we will present a code snippet to rename all methods of a class by replacing one substring with another. First, we find all methods of a given class with names that contain a substring `A`, then we rename those methods to replace `A` with another substring `B`.

```Smalltalk
"Class in which we want to rename the methods"
class := EpApplyPreviewerTest.
"Substring to replace"
from := 'With'.
"Substring to use"
to := 'Without'.

class methods
	select: [ :method | method selector includesSubstring: from ]
	thenDo: [ :method |
		"The permutation keeps the arguments in the same order"
		(ReRenameMethodRefactoring
			renameMethod: method selector
			in: class
			to: (method selector copyReplaceAll: from with: to)
			permutation: (1 to: method numArgs) asArray) execute ]
```

> This is the code for Pharo 12 and later. In Pharo 9 to 11, replace `ReRenameMethodRefactoring` by `RBRenameMethodRefactoring`.

> Be careful, this will also rename the senders of those methods and if you have two methods with the same name in the image, it might badly rename some of them. Use this only on methods with unique names.

## Get all senders/implementors of a selector
The selector of a method is kind of the equivalent of the signature of a method or function in other programming languages.
However, since Pharo is dynamically typed, this selector is only the name of the method, without the parameters.
For example, the selector of the method below is `#name:`

```Smalltalk
Example>>name: aString
	name := aString
```

For a given `CompiledMethod` in the system, its selector is accessible via the `#selector` message.

```Smalltalk
(Object >> #yourself) selector. "#yourself"
```

### Senders
To get all the senders of a selector across the image, simply call `#senders` on the selector:

```Smalltalk
#yourself senders
```

### Implementors
To get all `CompiledMethod`s implementing a method having a selector, simply call `#implementors` on the selector:

```Smalltalk
#yourself implementors
```

## Find dependencies on a package

In Pharo it is easy to find the dependencies of one package with the `Dependency Analyser` of the `Sources` menu.

To find the dependencies *on* a single package, among all the packages of the image, you can use this snippet:

```Smalltalk
report := StDependencyChecker new computeImageDependencies. "This takes some seconds and blocks the image."
report knownDependantsOf: 'Epicea' "Replace Epicea by the name of your package."
```

> This is the code for Pharo 13 and later. In Pharo 9 to 12, replace `StDependencyChecker` by `DADependencyChecker`.

## Embed an image (picture) into Pharo
If you want to add an image into Pharo, you will need to import it
```Smalltalk
ImageReadWriter formFromFileNamed: 'test.png'
```
and you may store it into the image for further reuse. This is achieved by encoding the image into a base 64 String. Then, the String can be stored in a method.
```Smalltalk
(Base64MimeConverter mimeEncode: 'test.png' asFileReference binaryReadStream) contents
```
Let's say we store the image base64 String in `Foo class>>#image`. To materialize a Form from this image, you can do:
```Smalltalk
Form fromBase64String: Foo image
```
