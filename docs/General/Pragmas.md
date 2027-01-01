# Pragmas


## Description

Pragmas in Pharo are annotations on `CompiledMethods`. They are used to attach additional properties to the methods to make those methods easily collectable through reflectivity and to ease the creation of special handlings.

Pragmas are part of Pharo's syntax and are declared like this: `<aPragma>`. They should be placed at the beginning of a method, after the method selector.

This documentation illustrates the use of pragmas by describing how to use them to annotate an application's parameters and generate documentation from those parameters comments.

## How to declare a new pragma

To declare a new pragma, you only need to add it to, at least, one method in the system.

For example, annotating an application parameter can be done as follow:

```Smalltalk
isInAdminMode
  "If this parameter is true, the application will allow one to access all the administration panels."
  
  <applicationParameter>
  ^ isAdminMode
```

Pragmas can take literals as a parameter in order to configure their future handling.

In our example, we might want to declare which parameters are optional.

```Smalltalk
isInAdminMode
  "If this parameter is true, the application will allow the user to access all the administration panels."
  
  <applicationParameterOptional: false>
  ^ isAdminMode
```

## Collect pragmas

Once defined, we need to be able to collect the pragmas either to modify them during the development or to use them to handle a feature of the application.

We will explore these possibilities in the following sections.

### Find pragmas in the IDE

During the development of the application, the developer might need to browse the current senders of a pragma. This can be done in the same way we browse method selectors in Pharo.

You can:

- Select a symbol which is the name of the pragma and type `CMD + n` (or `CTRL + n` depending on your operating system).
- Select a symbol which is the name of the pragma and right click on it then select `Code search... > Senders of it`.
- Type the name of the pragma in the Spotter (`SHIFT + ENTER` to open Spotter) followed by `#s` (for "Senders").
- Use the `Finder` (accessible via the menu through path: `Menubar -> Browse -> Finder`) and select the `Pragmas` mode.
- Send the message `senders` to a symbol which is the name of the pragma.

### Get the pragmas of a CompiledMethod

If you have a compiled method you can directly ask it its pragmas via the `#pragmas` method.

For example, you can browse all methods with a pragma like this:

```Smalltalk
SystemNavigation new browseAllSelect: [ :method | method pragmas isNotEmpty ]
```

### Collect pragmas in a hierarchy

When you want to use the pragmas in your application you have two ways to collect them. If you want to find the pragmas in one class or one hierarchy of class, you can use the `Pragma` class to collect them.

The Pragma class implements different ways to get to pragmas depending on your requirements.

You can use:

- `allNamed: aSymbol from: aSubClass to: aSuperClass`
- `allNamed: aSymbol from: aSubClass to: aSuperClass sortedByArgument: anInteger`
- `allNamed: aSymbol in: aClass`
- `allNamed: aSymbol in: aClass sortedByArgument: anInteger`
- ...

In our example, we might want to use this way of accessing our pragmas if all parameters are defined in a configuration object.

In that case, we can access them this way:

```Smalltalk
Pragma allNamed: #applicationParameterOptional: in: MyConfiguration
```

Or if we have a hierarchy of configurations:

```Smalltalk
Pragma allNamed: #applicationParameterOptional: from: MyConfiguration to: MyAbstractConfiguration
```

### Collect pragmas in the image

You can also use the Pragma class to collect pragmas in the entire image by using:

- `allNamed: aSymbol`

In our example we can access them this way:

```Smalltalk
Pragma allNamed: #applicationParameterOptional:
```

Or we can select only non optional parameters this way:

```Smalltalk
(Pragma allNamed: #applicationParameterOptional:) reject: [ :pragma | pragma argumentAt: 1 ]
```

A second, now less recommended way to collect pragmas, is to use the PragmaCollector. It is useful only if you need to be notified when pragmas are added or removed. This class can be configured with a query and will return all the pragmas matching the query.

To configure the PragmaCollector we need to implement a filter block. If we want to collect the `primitive:` pragmas:

```Smalltalk
PragmaCollector filter: [ :pragma | pragma selector = #primitive: ]
```

Once configured we can execute the collection of the pragmas by sending the method #reset to the pragma collector:

```Smalltalk
(PragmaCollector filter: [ :pragma | pragma selector = #primitive: ]) reset
```

Then you can iterate on the result using `#do:`, `#collect:`, `#reject:`, etc or use them directly through `#collected`. 

In our example we might want to access them this way:

```Smalltalk
(PragmaCollector filter: [ :pragma | pragma selector = #applicationParameterOptional: ]) reset collected
```

## Act on collected pragmas

Once collected, we need to use the pragmas to implement the feature we want.

For that, the pragmas can answer diverse messages to get their context. For example, they can answer to:

- `#method` : Returns the CompiledMethod in which the pragma is.
- `#arguments` : Returns the arguments of the pragma.
- `#argumentAt:` : Returns the value of the n-th argument of the pragma instance.
- `#argumentNamed:`: Returns the value of the argument following a subpart of the pragma selector.
- `#selector` : Returns the pragma selector.
- `#methodClass` : Returns the class in which the method containing the pragma is.

With that information, we can then build our handler.

The next snippet will collect the senders of our example pragma and generate user documentation about them:

```Smalltalk
String streamContents: [ :stream |
	stream
		<< 'Documentation';
		lf;
		lf.
	(Pragma allNamed: #applicationParameterOptional:) do: [ :pragma |
		stream
			<< '- ';
			<< pragma methodSelector.
		(pragma argumentAt: 1) ifTrue: [ stream << ' (Optional)' ].
		stream
			<< ': ';
			<< pragma method comment;
			lf ] ]
```

Here is an example on how to use `#argumentNamed:`:

```Smalltalk
(Pragma allNamed: #loaderNamed:priority:) select: [ :pragma | (pragma argumentNamed: #priority) > 0 ]
```

## Examples of pragma usage

Pragmas are used for many things in Pharo and you can find examples of their usage by browsing Pharo code using them.

For example, the setting framework is built with pragmas. The pragma `<systemsettings>` is used to register new settings in the settings browser.

Another example is the registration of the entries of the world menu, which is explained in the page [Menubar and World menu](MenuBar.md).

### Pragmas used in the IDE

Some pragmas are interesting to know in the Pharo IDE. You can find information on them on [this page](InterestingsToKnowForBeginners.md#useful-pragmas)

## See also

- [Pragmas: Literal Messages as Powerful Method Annotations](https://rmod-files.lille.inria.fr/Team/Texts/Papers/Duca16a-Pragmas-IWST.pdf)
