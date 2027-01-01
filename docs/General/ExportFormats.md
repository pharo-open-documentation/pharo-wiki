# Source Code Export formats

Pharo stores its source code in memory (by default) or in a snapshot of the memory when we save a Pharo image. This makes it complicated to manage source code in the long term or to collaborate with others.

In order to be able to save some source code in readable files, Pharo includes some textual export formats. This page will explain the main export formats used to save code in VCS such as git.

This page will present formats from the most recommended for new projects to the less recommended.



## Comparisons

### Overview 

|| Tonel | FileTree metadata less | FileTree metadata full |
| ------------- | ------------- |------------- |------------- |
| Works out of the box since Pharo | 6.1 | 4 | 3 |
| Older version supported after update | 4 | 4 | 3 |
| Export granularity | Class | Method | Method |
| Works well on Windows | :white_check_mark: | :x: | :x: |
| Easy to merge two branches | :white_check_mark: | :white_check_mark: | :x: |
| Takes a reasonable space on file system | :white_check_mark: | :x: | :x: |
| Works with Iceberg | :white_check_mark: | :white_check_mark: | :x: |
| Works with Monticello | :white_check_mark: | :white_check_mark: | :white_check_mark: |

### Supported Pharo versions

| Pharo Version | FileTree metadata full | FileTree metadata less | Tonel |
| ------------- | ------------- |------------- |------------- |
3 |  :white_check_mark: | :x: | :x: |
4 |  :white_check_mark: |  :white_check_mark: | Update Metacello + Install Tonel |
5 |  :white_check_mark: |  :white_check_mark: | Update Metacello + Install Tonel |
6.0 |  :white_check_mark: |  :white_check_mark: | Update Metacello + Install Tonel |
6.1 | :white_check_mark: | :white_check_mark: | :white_check_mark: |
7 | :white_check_mark: | :white_check_mark: | :white_check_mark: |
8 | :white_check_mark: | :white_check_mark: | :white_check_mark: |
9 to 11 | :white_check_mark: | :white_check_mark: | :white_check_mark: |
12 to 15 | Only by code, see [below](#filetree-metadata-full-supported-pharo-versions) | :white_check_mark: | :white_check_mark: |

## Tonel 

Tonel ([https://github.com/pharo-vcs/tonel](https://github.com/pharo-vcs/tonel)) is an export format introduced in Pharo 6.1. 

It creates one file by class or extended class and works well on Windows (compared to file tree).

### Tonel Pros and Cons

Pros

- Works well on Windows 
- Not much space lost because of small files
- Export readable files
- No problem during merge because of metadata

Cons

- Does not work out of the box before Pharo 6.1
- The format has multiple versions, and Pharo 12 and later do not export the same one by default as older Pharo versions (see [Tonel versions](#tonel-versions))

### Tonel supported Pharo versions

Tonel works out of the box in Pharo 6.1 and higher. But it is possible to make it work in Pharo 4 to 6.0 by updating Metacello and installing Tonel.

```Smalltalk
Metacello new
	baseline: 'Metacello';
	repository: 'github://Metacello/metacello:pharo-6.1_dev/repository';
	get.
Metacello new
	baseline: 'Metacello';
	repository: 'github://Metacello/metacello:pharo-6.1_dev/repository';
	onConflict: [:ex | ex allow];
	load.
Metacello new 
	repository: 'github://pharo-vcs/tonel';
	baseline: 'Tonel';
	load.
```

### Tonel versions

Tonel got multiple versions over the years, each tweaking the export format:

- version 1.0: original Tonel export format. It is the format exported by Pharo 9 to 11
- version 2.0: this version ensures that in the metadata the keys are symbols and the values are strings. This change happened in order to be compatible with GemStone. Note that this format was never used as a default export format of Pharo
- version 3.0: this version has the changes of the 2.0 but it also adds the properties `package` and `tag` to replace the `category` property for class definitions. This is to remove some ambiguity in the class definitions. It is the default export format since Pharo 12

Here is the definition of the same class, with the tag `Model` of the package `Sample`, and its method in the three versions:

=== "Tonel 3.0"

    ```
    Class {
    	#name : 'TonelSample',
    	#superclass : 'Object',
    	#instVars : [
    		'name'
    	],
    	#category : 'Sample-Model',
    	#package : 'Sample',
    	#tag : 'Model'
    }

    { #category : 'accessing' }
    TonelSample >> name [

    	^ name
    ]
    ```

=== "Tonel 2.0"

    ```
    Class {
    	#name : 'TonelSample',
    	#superclass : 'Object',
    	#instVars : [
    		'name'
    	],
    	#category : 'Sample-Model'
    }

    { #category : 'accessing' }
    TonelSample >> name [

    	^ name
    ]
    ```

=== "Tonel 1.0"

    ```
    Class {
    	#name : #TonelSample,
    	#superclass : #Object,
    	#instVars : [
    		'name'
    	],
    	#category : #'Sample-Model'
    }

    { #category : #accessing }
    TonelSample >> name [

    	^ name
    ]
    ```

In the version 3.0, the `category` property of the classes is kept by default for backward compatibility: Pharo 9 to 11 cannot export this format, but they can load it as long as this property is present. If your project does not need to be loaded in those versions, the property can be removed from the export with:

```Smalltalk
TonelWriterV3 isLegacyFormat: false
```

#### Choose the version used by a project

Since Pharo 12, it is possible to indicate in a Tonel project which version of Tonel to use to export the code. The file to update is the `.properties` file that is in the source folder and it should look like this:

```
{
	#format : #tonel,
	#version : #'1.0'
}
```

The version can be `1.0`, `2.0` or `3.0`. Without this property, the version 3.0 is used.

This is useful for example if a project has contributors on Pharo 11 using the v1 format and contributors on Pharo 12 or later using the v3 format, since Pharo 11 ignores this property and always exports the v1 format.

#### Convert a project to another version

When a project saved in the v1 format is committed from Pharo 12 or later, the files are converted little by little to the v3 format. If you want to convert all the files of a repository at once, to avoid having multiple pull requests with format changes, you can use the following script in Pharo 12 or later. It exports all the packages of the project that are loaded in your image, in the version set in the `.properties` file or in the version 3.0 by default.

```Smalltalk
| projectName repository |
projectName := 'ProjectNameInIceberg'.
repository := IceRepository repositories detect: [ :project | project name = projectName ].
repository workingCopy packages do: [ :package |
	IceLibgitTonelWriter forInternalStoreFileOut: package latestVersion mcVersion on: repository ]
```

**NOTE: you must ensure all your project packages are loaded in the image (check in the packages window of the repository in Iceberg, and right click to load any that are not).**

Once you have run this script, go to the folder of the repository in a terminal and run:

```bash
git commit -a -m "Update Tonel format to V3"
git push
```

## FileTree metadata less 

FileTree ([https://github.com/dalehenrich/filetree](https://github.com/dalehenrich/filetree)) is the first export format that was integrated with the goal of using Pharo with Git. The first version had a lot of metadata (see section [FileTree metadata full](#filetree-metadata-full)), the second removed most of it. 

This format exports one file per method. This can cause trouble with Windows because Windows has a maximum path and file name length of 255 characters. This limit can easily be reached with FileTree. 

Another problem of the FileTree format is that most Pharo methods are short and creating one file by method wastes a lot of space because the physical representation of files on a drive has a minimal size (4 KiB on NTFS file systems) that is larger than most Pharo methods. 

Its advantage compared to FileTree metadata full is that there is no problem during the merge of the source code thanks to the absence of metadata.

### FileTree metadata less Pros and Cons 

Pros

- Easy to browse the history of a method
- Present since Pharo 4 out of the box
- No problem during merge because of metadata

Cons

- Causes trouble on Windows
- Wastes space on the file system

### FileTree metadata less supported Pharo versions

FileTree metadata less is supported out of the box since Pharo 4.0 and cannot easily be used in older Pharo versions.

Iceberg can convert a project from FileTree to Tonel: right click on the repository and select *Extra > Convert repository sources to tonel*. 

## FileTree metadata full

FileTree metadata full ([https://github.com/dalehenrich/filetree](https://github.com/dalehenrich/filetree)) is the ancestor of FileTree metadata less and works in the same way but also exports a lot of metadata relating to the commits such as a commit message (different from the one of the VCS), the timestamp of the method compilation, etc.

This simplifies the tooling because the tools can get some information from the metadata instead of the VCS but it also creates a lot of trouble while merging two branches using this format.

Merges can be eased via this project: [https://github.com/ThierryGoubier/GitFileTree-MergeDriver](https://github.com/ThierryGoubier/GitFileTree-MergeDriver)

This format can be used via Monticello but not via Iceberg. Iceberg will ignore the format and export in FileTree metadata less.

### FileTree metadata full Pros and Cons

Pros

- Easy to browse the history of a method
- Present in most Pharo versions out of the box

Cons

- Causes trouble on Windows
- Wastes space on the file system
- Hard to merge two branches because of metadata
- Does not work with Iceberg, the default git tool since Pharo 7

### FileTree metadata full supported Pharo versions

This format works out of the box in most Pharo versions, from the Monticello browser.

Pharo 12 removed the Monticello browser, so this format can only be exported by code in Pharo 12 and later:

```Smalltalk
| repository workingCopy |
repository := MCFileTreeRepository new directory: 'path/to/folder' asFileReference; yourself.
workingCopy := MCWorkingCopy forPackageNamed: 'MyPackage'.
repository storeVersion: (workingCopy newVersionWithName: 'MyPackage-author.1' message: 'My message' in: repository)
```
