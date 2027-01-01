# Sessions Management


## Description

Pharo images have a concept of **Session**. On each image startup the current session is invalidated and a new session is created. A session starts when one opens a Pharo image and stops when one closes it.
Saving an image does not create a new session: the current session is stopped before the save and started again after it.
It is possible to hook your project to those sessions to perform actions such as executing code at startup, shutdown, image saving...

## Quick start

Here is a quick start to show how to set a class variable to the home folder of a user at startup and to remove this value at shut down. 

You need to do those actions in a `#startUp:` method and `#shutDown:` method on the class side of your class. 

```Smalltalk
MyClass class>>startUp: isImageStarting
	isImageStarting
		ifTrue: [ MyVariable := FileLocator home asFileReference ]
```

```Smalltalk
MyClass class>>shutDown: isImageQuitting
	isImageQuitting
		ifTrue: [ MyVariable := nil ]
```

Then you need to register the class in the `SessionManager` of Pharo. This is usually done in the `#initialize` method (class-side).

```Smalltalk
MyClass class>>initialize
	SessionManager default registerUserClassNamed: self name.
	self startUp: true. "Here we execute it to set up the value while loading the project."
```

## Register a class to the session manager

It is possible to register classes to the `SessionManager` of Pharo in order to be able to execute code at start-up, shut-down or when we save a Pharo image.

The simplest way to do that is to add this in the class initialization method of the class you want to register.

```Smalltalk
MyClass class>>initialize
	SessionManager default registerUserClassNamed: self name
```
  
Sometimes, the order of execution of start-up/shut-down actions might matter. To manage this, it is possible to set a priority. The smaller the number, the earlier the class is called at start-up. The shut-down actions are executed in the reverse order. The default priority is 100.
  
```Smalltalk
MyClass class>>initialize
	SessionManager default registerUserClassNamed: self name atPriority: 60
```
Registered handlers with lower priority will be executed first.
The actions registered using `#registerUserClassNamed:[atPriority:]` will be executed late in the startup list and early in the shutdown list.
It is possible to further refine the priorities using categories. 

The SessionManager has categories. `User` category is one of them. Categories have priorities between each other.
By default the system comes with those categories (sorted by their order of execution at start-up):

- System (`#registerSystemClassNamed:[atPriority:]`): manages system related modules such as FFI, Files, OSEnvironment, ...
- Network (`#registerNetworkClassNamed:`): manages network related modules such as Zinc or git.
- Graphical User Interface (`#registerGuiClassNamed:[atPriority:]`): manages GUI related modules such as events, sensors, morphic, ...
- Tools (`#registerToolClassNamed:`): manages the tools of Pharo IDE such as Code browser, Spotter, Inspector, ...
- User (`#registerUserClassNamed:[atPriority:]`): for the users to register their projects most of the time.

> Most of the time, users should use the `User` category. Use the other ones only if you know what you are doing.

It is possible to create a new category:

```Smalltalk
SessionManager default createCategory: aCategoryName.
SessionManager default createCategory: aCategoryName after: anotherCategoryName.
```

> It is not recommended to register a new category before the System, Network or GUI ones. If you do, be sure of what you are doing.

Then one can register classes in your new custom category:

```Smalltalk
SessionManager default register: (ClassSessionHandler forClassNamed: self name) inCategory: (SessionManager default categoryNamed: 'MyCategory').
SessionManager default register: (ClassSessionHandler forClassNamed: self name) inCategory: (SessionManager default categoryNamed: 'MyCategory') atPriority: 30.
```

## Start-up, Shut-down and Saving actions

Once a class is registered in the `SessionManager`, it is possible to add start-up and shut-down actions that will be executed when we open, close or save an image.

To register a start-up action, you need to implement a `#startUp:` method on the class side of your registered class.
This method is called in two situations: when you launch an image and after you save an image.
This method takes a boolean as parameter. The value of this parameter is true when we start the image and false when we save it. 

Example:

```Smalltalk
MyClass class>>startUp: isImageStarting
	Transcript traceCr:
		(isImageStarting
			ifTrue: [ 'Image is starting' ]
			ifFalse: [ 'Image was saved' ])
```

To register a shut-down action, you need to implement a `#shutDown:` method on the class side of your registered class.
This method is called in two situations: when you quit an image and when you save an image.
This method takes a boolean as parameter. The value of this parameter is true when we quit the image and false when we only save it. 

Example:

```Smalltalk
MyClass class>>shutDown: isImageQuitting
	Transcript traceCr:
		(isImageQuitting
			ifTrue: [ 'Image is quitting' ]
			ifFalse: [ 'Image is being saved' ])
```


## Checking the start-up and shut-down list

When manipulating sessions, it is sometimes interesting to check the current start-up and shut-down lists.

It is possible to do it this way:

```Smalltalk
SessionManager default startupList.
SessionManager default shutdownList.
```

The results of those methods are sorted by order of execution.
