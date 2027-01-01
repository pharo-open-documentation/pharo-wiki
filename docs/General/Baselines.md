# Baselines

Pharo projects often require a configuration to declare how they should be loaded. This configuration is done via **Baselines**. A baseline defines the packages of the project, their dependencies to each other and to external projects and independent sub-groups that can be loaded.

Adding a baseline to a project has some advantages:

- It makes it easier to load the project
- It makes it easier for others to contribute to your project
- It allows the users of the project to be unaware of the project's dependencies
- It makes explicit the dependencies of the project
- It ensures that packages and dependencies of the project are loaded in the right order

This documentation explains how to write a baseline and how to load the project described by this baseline.


## Quick start: loading a project

If a project provides a baseline, you can load it from the playground with only two options: the name of the baseline and the repository where the project is hosted.

```Smalltalk
Metacello new
	baseline: 'MaterialDesignLite';
	repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src';
	load
```

- `baseline:` is the name of the baseline without the `BaselineOf` prefix. Here it loads `BaselineOfMaterialDesignLite`.
- `repository:` is the location of the project in the form `github://{owner}/{projectName}:{version}/{subfolder}`. The version and subfolder are optional. The version can be: nothing (loads the branch `master`), a branch name, a tag/release or a commit SHA.

This loads the default group of the project. To load only some groups, use `load:`, or to handle conflicts, warnings or other options, see [How to load a git project using its baseline](#how-to-load-a-git-project-using-its-baseline).

## How to define Baselines

The first step to create a baseline is to create a new subclass of `BaselineOf`. In the following example, `MyProject` is to be substituted by the name of your project:

```Smalltalk
BaselineOf << #BaselineOfMyProject
	package: 'BaselineOfMyProject'
```

This class should be in its own package, separated from the other packages of the project. The package holding the baseline **must** have the same name as the baseline. To summarize, `BaselineOfMyProject` class is in the `BaselineOfMyProject` package.

Then, create a method that defines the spec of the project for the commit it will be included in.

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"The main code of the baseline will go here"
		]
```

> The name of this method does not have to be `#baseline:`; however, that is the name that is commonly used. In fact, it is the `<baseline>` pragma which specifies that the method defines the spec of the project.

Metacello then needs to know that your project has no metadata (this is the case of all the projects stored in Tonel or in metadataless FileTree). Otherwise, it cannot update the project once it is loaded.

=== "Pharo 12 and later"

    There is nothing to do. This is the default.

=== "Pharo 9 to 11"

    Add this method to your baseline:

    ```Smalltalk
    projectClass
    	^ MetacelloCypressBaselineProject
    ```

    The method is common to all projects using a metadataless format. The class it returns does not depend on the name of your baseline.

`MetacelloCypressBaselineProject` is deprecated in Pharo 14. If your project should be loadable both in Pharo 9 to 11 and in recent versions, use this version, which works everywhere:

```Smalltalk
projectClass
	^ Smalltalk globals at: #MetacelloCypressBaselineProject ifAbsent: [ super projectClass ]
```

### Define packages forming your project

To define the packages of the project, send the message `#package:` to the spec with the name of the package as argument.

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests';
				package: 'MyProject-Gui';
				package: 'MyProject-Gui-Tests';
				package: 'MyProject-Examples' ]
```

> Note: Packages are the most atomic entities managed by the baseline. It is not possible to declare entities at the package-tag granularity.

Defining packages is not enough to load them, because some of them might depend on other packages/projects. For example, `MyProject-Tests` needs to be loaded after `MyProject`.

To manage dependencies that are external to a project, see section *[Define external dependencies](#define-external-dependencies)*.

For dependencies between the packages of your project, you can use the message `#package:with:` to give more information to the spec.

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
			do: [
				"Packages"
				spec
					package: 'MyProject';
					package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
					package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
					package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
					package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ]
```

The method `#requires:` will define the list of dependencies of a specific package.

Another way to declare requirements is to use the method `#includes:`. This method takes a collection of declarations as a parameter and will notify Metacello that all of them should include the package if they are loaded. This is helpful when defining platform-specific requirements, in case we want one of our packages to come with a platform-dependent package, which depends on this package. See example in section *[Loads different packages depending on the Pharo version](#loads-different-packages-depending-on-the-pharo-version)*.

### Define external dependencies

Defining external dependencies can be done in different ways depending on where the dependency is hosted.

> To improve readability, I recommend extracting the definitions of dependencies into separate methods.

#### To other remote git projects

To depend on a git project, you can use the method `#baseline:with:`.

```Smalltalk
spec
	baseline: '{BaselineName}'
	with: [ spec repository: '{prefix}://{url}:{owner}/{projectName}:{version}/{subfolder}' ]
```

This snippet should be configured with:

- `{BaselineName}`: The name of the baseline to load (e.g, `'MaterialDesignLite'` to load `BaselineOfMaterialDesignLite`)
- `{prefix}`: This is host-specific:
  - `github` for github
  - `bitbucket` for bitbucket
  - `gitlab` for gitlab
  - `git` for others (and {url} is thus mandatory)
- `{url}`: Base url to the git host. Mandatory when prefix `git` is used, optional for other prefixes (can be useful for self hosted gitlab for example)
- `{owner}`: Name of the user or organization hosting the project
- `{projectName}`: Name of the project
- `{version}`: This parameter is optional. It can be the name of a branch, a tag like `'v1.2.0'` or `'v1.x.x'`, or the SHA of a commit. Without it, Metacello clones the branch `master`, so give it when the main branch of the project has another name, such as `main`. If the project is already in your Iceberg repositories, the branch currently checked out is used.
- `{subfolder}`: This parameter is optional in case the code is not at the root of the project. It should point to the sub-folder containing the code

Example:

```Smalltalk
spec
	baseline: 'MaterialDesignLite'
	with: [ spec repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src' ]
```

##### Depend on a subset of a git project

Some projects define `groups` in their baselines. They are subsets of the project that can be loaded independently.
The previous snippet can also be customized to load only a specific group of the dependency like this:


```Smalltalk
spec
	baseline: 'MaterialDesignLite'
	with: [
		spec
			loads: #('Extensions');
			repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src' ]
```

Once the dependency is defined, add `BaselineName` to the list of the required dependencies of the package depending on it.

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Dependencies"
			self materialDesignLite: spec.

			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject' 'MaterialDesignLite') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ].
```

```Smalltalk
materialDesignLite: spec
	spec
		baseline: 'MaterialDesignLite'
		with: [
			spec
				loads: #('Extensions');
				repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src'
		]
```

##### Depends on the same project with different groups

In some cases your project might depend on an external project, but two packages of your project depend on different groups of this external project.

You can use the message `#project:copyFrom:with:` to create a new dependency spec.

```Smalltalk
materialDesignLite: spec
	spec
		baseline: 'MaterialDesignLite' with: [ spec repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src' ];
		project: 'MaterialDesignLiteExtensions' copyFrom: 'MaterialDesignLite' with: [ spec loads: #('Extensions') ]
```

Then you can use the new project name in the specification of dependencies.

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Dependencies"
			self materialDesignLite: spec.

			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject' 'MaterialDesignLiteExtensions') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests' 'MaterialDesignLite' "We load the version containing MDL tests for our tests only") ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ].
```

```Smalltalk
materialDesignLite: spec
	spec
		baseline: 'MaterialDesignLite' with: [ spec repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src' ];
		project: 'MaterialDesignLiteExtensions' copyFrom: 'MaterialDesignLite' with: [ spec loads: #('Extensions') ]
```

#### To a local git project

Sometimes we do not have access to a network, so we want to define dependencies to local git repositories.

This works like in the previous section, but with this repository format:

```Smalltalk
spec
	baseline: 'MaterialDesignLite'
	with: [ spec repository: 'gitlocal://full/path/to/repository' ]
```

### Import names from a dependency

When a package requires a name that is not defined in your baseline but is provided by one of your dependencies, you can tell Metacello to import that name from the dependency with `#import:` or `#import:provides:`.

- `spec import: 'Sample'` allows the dependency `'Sample'` to provide any of the required names that are not defined in your baseline.
- `spec import: 'Sample' provides: #('Sample Core')` only allows the dependency `'Sample'` to provide the listed names.

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Dependencies"
			spec
				baseline: 'Sample' with: [ spec repository: 'github://dalehenrich/sample:master/repository' ];
				baseline: 'Example' with: [ spec repository: 'github://dalehenrich/example:master/repository' ].
			spec import: 'Sample' provides: #('Sample Core').
			spec import: 'Example' provides: #('Example Core').

			"Packages"
			spec
				package: 'MyProject' with: [ spec requires: #('Sample Core' 'Example Core') ] ]
```

Metacello inserts the imported names at the position of the dependency in the load order. Each imported name is loaded from the dependency only, without loading its whole default group.

> `#import:` and `#import:provides:` can only be used with baseline dependencies, not with `#project:with:` dependencies.

### Groups

Sometimes we don't want to load the full project, but just a sub part, e.g.:

- Only the model of a project is needed without the UI (for example to build an alternative UI)
- Only the core of the project is needed without the tests and examples
- The project has some optional modules
- etc.

To manage such cases, baselines have the concept of a `Group`. A group is a loadable spec containing only a sub part of the project.

They can be declared with the `#group:with:` message. The second parameter defines the content of the group. The content can either be a package name, a dependency name, or even another group name.

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ].

			"Groups"
			spec
				group: 'Model' with: #('MyProject');
				group: 'Tests' with: #('MyProject-Tests' 'MyProject-Gui-Tests');
				group: 'Gui' with: #('MyProject-Gui');
				group: 'Example' with: #('MyProject-Examples');
				group: 'All' with: #('Model' 'Tests' 'Gui' 'Example') ]
```

> To load a project with a given group, you can check the section [loading groups](#loading-groups).

#### The default group

Each baseline has a default group named `'default'`. This group includes all the packages and the dependencies declared in the baseline.

When using the message `#load` with Metacello, or when not specifying the group of a dependency, it will load the "default" group.

This group can be redefined to change what will be loaded by default in a project.

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ].

			"Groups"
			spec
				group: 'default' with: #('Model' 'Gui');
				group: 'Model' with: #('MyProject');
				group: 'Tests' with: #('MyProject-Tests' 'MyProject-Gui-Tests');
				group: 'Gui' with: #('MyProject-Gui');
				group: 'Example' with: #('MyProject-Examples');
				group: 'All' with: #('Model' 'Tests' 'Gui' 'Example') ]
```

### Pre/post load actions

Baselines provide some hooks to execute some code when loading a project.

Those hooks are:

- `#preLoadDoIt:` which is executed after the code and dependencies are resolved and fetched, but before the code is loaded.
- `#postLoadDoIt:` which is executed when the project finishes loading.

Those methods take a symbol as parameter, which should be the name of a method of the baseline that should be executed by the hook.

Those methods can take two optional parameters:

- A Metacello loader containing information on the current project to load
- A Metacello spec containing information on the project spec

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			spec preLoadDoIt: #'preload:package:'.
			spec postLoadDoIt: #'postload:package:'.

			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ]
```

```Smalltalk
preload: loader package: packageSpec

	Transcript crLog: 'The fetch was finished. Now let''s load the project'
```

```Smalltalk
postload: loader package: packageSpec

	Transcript crLog: 'Project loaded!'
```

#### Pre/post load actions scoped to a dependency

It is also possible to execute some code around the loading of a dependency instead of the whole project.

=== "Pharo 12 and later"

    Attach the hooks to the package of your project which requires the dependency, in the second parameter block of `#package:with:`:

    - The pre-load hook is executed after the dependency is loaded and before your package is loaded.
    - The post-load hook is executed after your package is loaded.

    ```Smalltalk
    baseline: spec
    	<baseline>
    	spec
    		for: #common
    		do: [
    			"Dependencies"
    			spec
    				baseline: 'MaterialDesignLite'
    				with: [ spec repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src' ].

    			"Packages"
    			spec
    				package: 'MyProject';
    				package: 'MyProject-Gui' with: [ spec
    					requires: #('MyProject' 'MaterialDesignLite');
    					preLoadDoIt: #'materialDesignLiteLoaded:package:' ] ]
    ```

    > The hooks declared on the dependency itself, as in Pharo 9 to 11, are accepted but never executed.

=== "Pharo 9 to 11"

    Declare the hooks in the second parameter block of `#baseline:with:`, next to the repository of the dependency:

    - The pre-load hook is executed after the baseline of the dependency is loaded and before its code is loaded.
    - The post-load hook is executed after the code of the dependency is loaded.

    Those hooks are only executed when the dependency is part of what is loaded. If the group being loaded does not include the dependency, its hooks are not executed.

    ```Smalltalk
    baseline: spec
    	<baseline>
    	spec
    		for: #common
    		do: [
    			"Dependencies"
    			spec
    				baseline: 'MaterialDesignLite'
    				with: [ spec
    					repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src';
    					preLoadDoIt: #'preloadMaterialDesignLite:package:';
    					postLoadDoIt: #'materialDesignLiteLoaded:package:' ].

    			"Packages"
    			spec
    				package: 'MyProject';
    				package: 'MyProject-Gui' with: [ spec requires: #('MyProject' 'MaterialDesignLite') ] ]
    ```

    ```Smalltalk
    preloadMaterialDesignLite: loader package: packageSpec

    	Transcript crLog: 'MaterialDesignLite is about to be loaded'
    ```

The hook methods take the same optional parameters as the project-level hooks:

```Smalltalk
materialDesignLiteLoaded: loader package: packageSpec

	Transcript crLog: 'MaterialDesignLite is loaded'
```

### Loads different packages depending on the Pharo version

It might be useful to load some packages in specific Pharo versions only. For example, if we have a compatibility package for Pharo 9, we do not want to load it in Pharo 14.

This is possible with the different spec attributes.

Up until now we defined everything in a spec for `#common`, which applies to all versions of Pharo. But it's possible to define a spec for specific Pharo versions or even other Smalltalk environments.

We can add in the baseline a special `#for:do:` command taking as parameter a specific attribute.

Every Pharo version contains some default attributes. For a Pharo version X we have:

- `#pharo`
- `#'pharoX.x'`
- `#'pharoX.0.x'`

For example for Pharo 14:

- `#pharo`
- `#'pharo14.x'`
- `#'pharo14.0.x'`

Those attributes can be used to define a spec that will be executed only in the images containing the corresponding tags.

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ].

	spec
		for: #'pharo9.x'
		do: [ spec
			package: 'MyProject' with: [ spec requires: #('MyProject-Pharo9') ];
			package: 'MyProject-Pharo9' ].
	spec
		for: #(#'pharo9.x' #'pharo10.x' #'pharo11.x')
		do: [ spec
			package: 'MyProject' with: [ spec requires: #('MyProject-Pharo9To11') ];
			package: 'MyProject-Pharo9To11' ]
```

The `#includes:` method explained in section *[Define packages forming your project](#define-packages-forming-your-project)* is often useful when dealing with platform-specific requirements. Imagine your package `MyProject` will work in Pharo 9 only if `MyProject-Pharo9` is present, but `MyProject-Pharo9` depends on `MyProject`. This can be resolved like this:

Example:

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ].

	spec
		for: #'pharo9.x'
		do: [ spec
			package: 'MyProject' with: [ spec includes: #('MyProject-Pharo9') ];
			package: 'MyProject-Pharo9' with: [ spec requires: #('MyProject') ] ].
	spec
		for: #(#'pharo9.x' #'pharo10.x' #'pharo11.x')
		do: [ spec
			package: 'MyProject' with: [ spec requires: #('MyProject-Pharo9To11') ];
			package: 'MyProject-Pharo9To11' ]
```

### Define custom attributes

On top of attributes from Pharo, it's also possible to define our own attributes.

We override the method `#customProjectAttributes` to return the custom attributes depending on the environment.

For example:

```Smalltalk
customProjectAttributes
	OSPlatform current isMacOS ifTrue: [ ^ #(#MacOS) ].
	OSPlatform current isUnix ifTrue: [ ^ #(#Unix) ].
	OSPlatform current isWindows ifTrue: [ ^ #(#Windows) ]
```

Then they can be used in the baseline.

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ].

	spec
		for: #(#'MacOS' #'Unix') do: [
			self osSubprocess: spec.
			spec package: 'MyProject' with: [ spec requires: #('OSSubprocess') ] ];
		for: #'Windows' do: [
			self osWinSubprocess: spec.
			spec package: 'MyProject' with: [ spec requires: #('OSWinSubprocess') ] ]
```

```Smalltalk
osSubprocess: spec
	spec
		baseline: 'OSSubprocess'
		with: [ spec repository: 'github://pharo-contributions/OSSubprocess:v1.0.1/repository' ]
```

```Smalltalk
osWinSubprocess: spec
	spec
		baseline: 'OSWinSubprocess'
		with: [ spec repository: 'github://pharo-contributions/OSWinSubprocess:v1.1/src' ]
```

### Loading types

Baselines support different loading types. The loading types define how Metacello loads the project.

#### Linear loading

By default, a baseline uses linear loading, which means packages are loaded one by one with their requirements loaded before them.

#### Atomic loading

This load type forces Metacello to load the full project in an atomic load. This is useful when a project has cyclic dependencies that cannot be resolved. For example it's useful to do an atomic load of Pharo's Kernel and Collections, since they depend on each other.

To define atomic loading, override the method `#project`:

```Smalltalk
project
	^ super project
		loadType: #atomic;
		yourself
```

### Full example

Here is an example with all previous features illustrated:

```Smalltalk
"baseline"
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			spec preLoadDoIt: #'preload:package:'.
			spec postLoadDoIt: #'postload:package:'.

			"Dependencies"
			self materialDesignLite: spec.

			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject' 'MaterialDesignLiteExtensions') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests' 'MaterialDesignLite' "We load the version containing MDL tests for our tests only") ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ].

			"Groups"
			spec
				group: 'Model' with: #('MyProject');
				group: 'Tests' with: #('MyProject-Tests' 'MyProject-Gui-Tests');
				group: 'Gui' with: #('MyProject-Gui');
				group: 'Example' with: #('MyProject-Examples');
				group: 'All' with: #('Model' 'Tests' 'Gui' 'Example') ].

	spec
		for: #'pharo9.x'
		do: [ spec
			package: 'MyProject' with: [ spec includes: #('MyProject-Pharo9') ];
			package: 'MyProject-Pharo9' with: [ spec requires: #('MyProject') ] ].

	spec
		for: #(#'pharo9.x' #'pharo10.x' #'pharo11.x')
		do: [ spec
			package: 'MyProject' with: [ spec requires: #('MyProject-Pharo9To11') ];
			package: 'MyProject-Pharo9To11' ].

	spec
		for: #(#'MacOS' #'Unix') do: [
			self osSubprocess: spec.
			spec package: 'MyProject' with: [ spec requires: #('OSSubprocess') ] ].

	spec
		for: #'Windows' do: [
			self osWinSubprocess: spec.
			spec package: 'MyProject' with: [ spec requires: #('OSWinSubprocess') ] ]
```

```Smalltalk
"accessing. Only needed to load the project in Pharo 9 to 11"
projectClass
	^ Smalltalk globals at: #MetacelloCypressBaselineProject ifAbsent: [ super projectClass ]
```

```Smalltalk
"dependencies"
materialDesignLite: spec
	spec
		baseline: 'MaterialDesignLite' with: [ spec repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src' ];
		project: 'MaterialDesignLiteExtensions' copyFrom: 'MaterialDesignLite' with: [ spec loads: #('Extensions') ]
```

```Smalltalk
"dependencies"
osSubprocess: spec
	spec
		baseline: 'OSSubprocess'
		with: [ spec repository: 'github://pharo-contributions/OSSubprocess:v1.0.1/repository' ]
```

```Smalltalk
osWinSubprocess: spec
	spec
		baseline: 'OSWinSubprocess'
		with: [ spec repository: 'github://pharo-contributions/OSWinSubprocess:v1.1/src' ]
```

```Smalltalk
"accessing"
customProjectAttributes
	OSPlatform current isMacOS ifTrue: [ ^ #(#MacOS) ].
	OSPlatform current isUnix ifTrue: [ ^ #(#Unix) ].
	OSPlatform current isWindows ifTrue: [ ^ #(#Windows) ]
```

```Smalltalk
"actions"
preload: loader package: packageSpec

	Transcript crLog: 'The fetch was finished. Now let''s load the project'
```

```Smalltalk
"actions"
postload: loader package: packageSpec

	Transcript crLog: 'Project loaded!'
```

```Smalltalk
"accessing"
project
	^ super project
		loadType: #atomic;
		yourself
```

## How to load a git project using its baseline

When you have a project with a *Baseline*, it is possible to load it in a Pharo image if the project is compatible with the Pharo version.

Here we explain how to load a git project via its baseline.

### From the playground

The first way to load a project is to create a *Metacello* request programmatically and to execute it. This request looks like this:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	load
```

Note the three steps:

1. Create a new Metacello request
2. Configure it (declare the repository of the project, specify the version, the baseline, optional options...)
3. Launch the loading

To configure the request, some options are necessary and some are optional. We cover in the next two sub sections how to configure the loading of a project hosted on git, and then we detail optional parameters. Projects stored on SmalltalkHub or SqueakSource are covered in [Deprecated Configuration usage](#deprecated-configuration-usage).

#### Project managed with Git

To load a project from git you need to execute an expression like this:

```Smalltalk
Metacello new
	repository: {repository};
	baseline: {baselineName};
	load
```

This command has two parameters:

- `repository` defines the location of the git project, the version of the project to load and the subdirectory in which the project is stored.
- `baselineName` is the name of the baseline to load. For example to load the `MaterialDesignLite` project, the baseline name is `MaterialDesignLite` to load the project with `BaselineOfMaterialDesignLite`.

The repository parameter is a string that can take different forms depending on if the project is local or hosted remotely.

##### Project from github/gitlab/bitbucket

The repository parameter to load a project from github/gitlab/bitbucket takes this form:

`{prefix}://{optionalHostname}:{owner}/{projectName}:{version}/{subFolder}`

This snippet should be configured with:

- `{prefix}`: This is host-specific:
  - `github` for github
  - `bitbucket` for bitbucket
  - `gitlab` for gitlab
- `{optionalHostname}`: Optional server host, for private git servers
- `{owner}`: Name of the user or organization hosting the project
- `{projectName}`: Name of the project
- `{version}`: This parameter is optional. It can be the name of a branch, a tag like `'v1.2.0'` or `'v1.x.x'`, or the SHA of a commit. Without it, Metacello clones the branch `master`, so give it when the main branch of the project has another name, such as `main`. If the project is already in your Iceberg repositories, the branch currently checked out is used.
- `{subfolder}`: This parameter is optional in case the code is at the root of the project. It should point to the sub-folder containing the code.

Example: loading from Github.

```Smalltalk
Metacello new
	repository: 'github://DuneSt/MaterialDesignLite:v1.x.x/src';
	baseline: 'MaterialDesignLite';
	load
```

Example: loading from a private Gitlab host.

```Smalltalk
Metacello new
	baseline: 'Ghost';
	repository: 'gitlab://gitlab.inria.fr:RMOD/Ghost';
	load
```

Metacello also comes with some syntactic sugar to define the repository to github or bitbucket:

- *Github*: `Metacello>>githubUser:project:commitish:path:`
- *Bitbucket*: `Metacello>>bitbucketUser:project:commitish:path:`

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	load
```

##### Project from local repository

To load a project from a local repository you can use this form to declare the repository:

`'{prefix}://{full/path/to/repository}/{subFolder}'`

This snippet should be configured with:

- `{prefix}`: This is specific to the file format:
  - `filetree` for a Filetree project
  - `tonel` for a Tonel project
- `{full/path/to/repository}`: is the path to the project on the file system
- `{subfolder}`: This parameter is optional in case the code is at the root of the project. It should point to the subfolder containing the code.

Example:

```Smalltalk
Metacello new
	repository: 'tonel://C:\Users\Cyril\GitRepositories\Native-Browser\src';
	baseline: 'NativeBrowser';
	load
```

#### Project without repository

It is possible to use Metacello without specifying any repository. This can be useful for defining all project dependencies in a baseline and then loading them with Metacello.

```Smalltalk
Metacello new
	baseline: #TinyBlog;
	load
```

#### Loading groups

Sometimes we want to load only specific groups of a project. This can be done by replacing the `load` selector by `load:`.

The `load:` selector takes a string or a collection of strings as parameter. Each string represents a group name from the baseline.

Examples:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	load: 'Extensions'
```

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	load: #('Extensions' 'Widgets')
```

#### Conflict, Upgrade and Downgrade resolution

Sometimes there can be conflicts, updates or downgrades while loading a project.

For example, imagine in an image the project `ProjA` at version v1.0.0. We want to load our project `ProjB` that depends on `ProjA` version v2.0.0., `ProjC` version v1.0.0, and `ProjD` that loads also `ProjC` version v2.0.0.

If we load `ProjB` in those conditions, we will have two problems:

- The update of `ProjA` from v1.0.0 to v2.0.0
- A conflict between `ProjC` v1.0.0 and v2.0.0

To manage those cases we can use the options `onConflict:` and `onUpgrade:`.

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	onConflict: [ :conflict | conflict useIncoming ];
	onUpgrade: [ :upgrade | upgrade useIncoming ];
	load
```

Use `useLoaded` instead of `useIncoming` to keep the version already in the image.

> Pharo 9 to 14 also have the option `onDowngrade:`. It is deprecated in Pharo 15, where a downgrade is a conflict like the others.

A last conflicting situation happens if Pharo includes a project in the default distribution and you want to load a new version. To manage this case you have the `ignoreImage` option.

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	onConflict: [ :conflict | conflict useIncoming ];
	onUpgrade: [ :upgrade | upgrade useIncoming ];
	ignoreImage;
	load
```

#### Manage warnings

In some cases a project has problems during the loading, for example, if a package loaded is missing a dependency. When this happens, Metacello will raise a warning. Most of the time the projects can still work, at least partially. If you do not want Metacello to open a warning, you can log it instead with the option `onWarningLog`, or manage it yourself with the option `onWarning:`. The block of `onWarning:` must resume the warning, otherwise the loading stops there.

Examples:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	onWarning: [ :warning |
		Transcript crShow: warning.
		warning resume ];
	load
```

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	onWarningLog;
	load
```

### From Iceberg

*Iceberg* is the tool of Pharo to manage git repositories. It allows the developer to load a project via a user interface. You can open it from the menu `Browse > Git Repositories Browser` (`Browse > Iceberg` in Pharo 9 and 10).

The first step is to add your git project to Iceberg. Then right-click on the project name to access a `Metacello` sub-menu. You can either load the default group of the project, or choose the groups to load.

![Interface of Iceberg to load a project](Baselines_Image_LoadBaselineViaIceberg.png?raw=true "Interface of Iceberg to load a project")

## Other features

This section covers other features of baselines and Metacello.

### Metacello lock feature

In the normal course of loading and upgrading, you want the correct version of dependent projects loaded. However, there are some special cases where automatic upgrading isn't desirable:

- You may be actively developing a particular version of a project and you don't want the project upgraded (or downgraded) out from under you.
- You may be working with a git checkout of a project and you want to continue using the git checkout.
- You may not want to have particular projects upgraded automatically.

The `lock` command forces a particular version.

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.1.0' path: 'src';
	baseline: 'MaterialDesignLite';
	lock
```

This example will lock the project MaterialDesignLite to version v1.1.0.

You can check the list of locked projects via this snippet:

```Smalltalk
Metacello registrations select: [ :registration | registration locked ]
```

> `Metacello registry locked` also exists, but it fails in Pharo 12 and 13.

If you wish to unlock a project, you can use the `unlock` message.

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.1.0' path: 'src';
	baseline: 'MaterialDesignLite';
	unlock
```

Since Pharo 10, a locked dependency is skipped during the loading of a project. In Pharo 9, you can do some specific actions when you encounter a lock. For this you can use the `onLock:` message. `honor` keeps the locked version and `break` replaces it.

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.1.0' path: 'src';
	baseline: 'MaterialDesignLite';
	onLock: [ :lock :loaded :incoming |
		loaded baseName = 'MyProject'
			ifTrue: [ lock break ]
			ifFalse: [ lock honor ] ];
	load
```

### Metacello get feature

Metacello includes a command to load the baseline of a project into the image. This is useful in two cases:

- You want to load only the baseline of the project
- You already have an obsolete baseline in your image and you want to update it before loading the project

To do that you can use the `get` command.

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	get
```

### Metacello fetch feature

The fetch command downloads all of the packages without loading them. This includes the packages of the project but also their dependencies.

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	fetch
```

You can also specify a group:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	fetch: #('Extensions' 'Widgets')
```

The fetch command duplicates what the load command would do, which means if a package is already loaded in the image, it will not be fetched. To fetch packages regardless of what is loaded in the image, use the `ignoreImage` option:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	ignoreImage;
	fetch
```

### Metacello record feature

The `record` command performs the same function as the `fetch` command, without actually downloading any files. As a consequence, it can give you a quick report of what packages will be loaded into your image. The recording will be produced in the `Transcript` (cmd + o + t).

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	record
```

### Metacello listing feature

Metacello keeps a registry of the projects it loaded. The `list` command gives the specs of a project of this registry:

```Smalltalk
Metacello registry
	baseline: 'MaterialDesignLite';
	list
```

To get all the projects, or to select some of them, use the registrations:

```Smalltalk
Metacello registrations select: [ :registration | registration baseName beginsWith: 'Material' ]
```

Those commands need to be inspected to see the list.

> In Pharo 15, the registry also contains the projects included in the default distribution of Pharo.

### Metacello silently feature

By default, Metacello shows progress bars while it fetches and loads a project. The `silently` option disables them, which can speed up loading.

Example:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'v1.x.x' path: 'src';
	baseline: 'MaterialDesignLite';
	silently;
	load
```

> The speed-up from `silently` is only noticeable since Pharo 14.

## See also

- Deep into pharo: [Chapter 9, Managing Projects with Metacello](http://files.pharo.org/books-pdfs/deep-into-pharo/2013-DeepIntoPharo-EN.pdf)
- [Metacello documentation](https://github.com/Metacello/metacello/tree/master/docs)

## Deprecated Configuration usage

Configurations (`ConfigurationOf...` classes) were used to store code outside of GitHub, for example on [SmalltalkHub](http://smalltalkhub.com) or SqueakSource. Their support was dropped in Pharo 12.

This section is only kept to load old code in Pharo 11 or older. For new projects, use a baseline hosted on git as described in the rest of this page.

### Depend on a configuration

Depending on a [Smalltalkhub](http://smalltalkhub.com) project is done via `#project:with`.

```Smalltalk
spec
	project: '{DependencyName}'
	with: [ spec
		className: #ConfigurationOf{ConfigurationName};
		versionString: #'{Version}';
		repository: 'http://smalltalkhub.com/mc/{owner}/{repositoryName}/main/' ]
```

The snippet should be configured with:

- `{DependencyName}`: It can be anything from your packages, groups and other dependencies names. It will be used to define dependency to this project in your packages/groups
- `{ConfigurationName}`: It is the name of the configuration you wish to reference
- `{Version}`: Name of the version you wish to reference. It can be something like `'development'`, `'stable'`, `'release1'`, `'1.2.6'`, `'1.0-baseline'`, etc.
- `{owner}`: Name of the team or user hosting the project
- `{repositoryName}`: Name of the repository on SmalltalkHub

Example:

```Smalltalk
spec
	project: 'Magritte3'
	with: [ spec
		className: #ConfigurationOfMagritte3;
		versionString: #'release3';
		repository: 'http://smalltalkhub.com/mc/Magritte/Magritte3/main/' ]
```

As for git-hosted repositories, you can ask for a specific group:

```Smalltalk
spec
	project: 'Magritte3'
	with: [ spec
		className: #ConfigurationOfMagritte3;
		versionString: #'release3';
		loads: #('Seaside');
		repository: 'http://smalltalkhub.com/mc/Magritte/Magritte3/main/' ]
```

You can now use the dependency names to add the project as a dependency of your packages.

```Smalltalk
baseline: spec
	<baseline>
	spec
		for: #common
		do: [
			"Dependencies"
			self magritte3: spec.

			"Packages"
			spec
				package: 'MyProject';
				package: 'MyProject-Tests' with: [ spec requires: #('MyProject') ];
				package: 'MyProject-Gui' with: [ spec requires: #('MyProject' 'Magritte3') ];
				package: 'MyProject-Gui-Tests' with: [ spec requires: #('MyProject-Tests') ];
				package: 'MyProject-Examples' with: [ spec requires: #('MyProject-Gui') ] ].
```

```Smalltalk
magritte3: spec
	spec
		project: 'Magritte3'
		with: [ spec
			className: #ConfigurationOfMagritte3;
			versionString: #'release3';
			loads: #('Seaside');
			repository: 'http://smalltalkhub.com/mc/Magritte/Magritte3/main/' ]
```

### Depend on a configuration with `#configuration:with:`

A configuration can also be declared with `#configuration:with:`:

```Smalltalk
processWrapper: spec
	spec
		configuration: 'ProcessWrapper'
		with: [
			spec
				versionString: '1.2';
				repository: 'http://smalltalkhub.com/mc/hernan/ProcessWrapper/main' ]
```

### Load a project from a configuration

To load a project from Smalltalkhub you need to execute an expression like this:

```Smalltalk
Metacello new
	repository: 'http://smalltalkhub.com/mc/{owner}/{repositoryName}/main';
	configuration: {configurationName};
	version: {version};
	load
```

This command has two parameters:

- `owner`: Name of the team or user hosting the project
- `repositoryName`: Name of the repository on SmalltalkHub
- `configurationName` is the name of the configuration to load. For example to load the `MaterialDesignLite` project, the baseline name is `MaterialDesignLite` to load the project with `BaselineOfMaterialDesignLite`.
- `{version}`: Name of the version you wish to reference. It can be something like `'development'`, `'stable'`, `'release1'`, `'1.2.6'`, `'1.0-baseline'`, etc.

Example:

```Smalltalk
Metacello new
	repository: 'http://smalltalkhub.com/mc/Seaside/Seaside31/main';
	configuration: 'Seaside3';
	version: #stable;
	load
```

You can also use `Metacello>>smalltalkhubUser:project:`:

```Smalltalk
Metacello new
	smalltalkhubUser: 'Seaside' project: 'Seaside31';
	configuration: 'Seaside3';
	version: #stable;
	load
```

### Conflicts between SmalltalkHub and git versions

Here is a last example of conflict management. The Pharo community was previously on a version control system called Monticello. Most of the community has now migrated to GitHub. Some of the projects exist on Smalltalkhub (managed with Monticello) and on GitHub. It's not unusual to have conflict between the two.

Here is a little script that loads the version managed with git when the project name is the same:

```Smalltalk
Metacello new
	githubUser: 'DuneSt' project: 'MaterialDesignLite' commitish: 'master' path: 'src';
	baseline: 'MaterialDesignLite';
	onConflict: [ :conflict :loaded :incoming |
		loaded projectName = incoming projectName
			ifTrue: [
				loaded projectSpec isBaselineOfProjectSpec
					ifTrue: [ conflict useLoaded ]
					ifFalse: [ conflict useIncoming ] ]
			ifFalse: [ conflict resume ] ];
	load
```
