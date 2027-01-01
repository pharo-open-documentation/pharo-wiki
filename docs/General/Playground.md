# Playground

Playground is a tool that is most often used for typing Pharo expressions and executing them but it can be used as a scratchpad area where fragments of Pharo code can be entered, stored, edited and evaluated.

You can open a Playground with the menu entry *Browse > Playground* of the menubar, or with the shortcut `cmd/ctrl + o, p` (`cmd/ctrl + o, w` in Pharo 9 to 12):

![open playground from the image](Playground_open_from_image.png)

## Basic usage
The Playground can be used to quickly execute Pharo code. You can write something and then do operations on the code, such as:

### Do it 
Shortcut: `cmd/ctrl + d` It executes the code/expression.

![Do it command on playground](Playground_do_it.png)

### Print it
Shortcut: `cmd/ctrl + p` It compiles the expression, executes it, sends the message `printString` to the result and displays the resulting string.

![Print it command on playground](Playground_print_it.png)
![Print it result on playground](Playground_print_result.png)

### Do it and go
Shortcut: `cmd/ctrl + g` It executes the code and opens a navigable inspector on the side of the playground. It allows us to browse the object structure.

![Do it and go on the playground](Playground_do_it_and_go.png)

### Inspect it
Shortcut: `cmd/ctrl + i` It executes the code and opens a navigable inspector outside of the playground. It allows us to browse the object structure.

![Inspect on Time now](Playground_inspect_on_Time_now.png)

> The text above the tabs tells us that `6:24:39.407812 pm` is an instance of the class `Time`. The tabs show the object in different ways. The tab *Raw* allows us to browse the instance variables of the object and their values. The bottom panel can be used to write expressions to send messages to the object. See the page on the [Inspector](Inspector.md).

### Basic inspect it
Shortcut: `cmd/ctrl + shift + i` It opens a minimal inspector on the result of the expression. (Might be useful if you work on the Inspector, for example)

> This does not exist anymore since Pharo 14. Use `Inspect it` instead.

### Debug it
Shortcut: `cmd/ctrl + shift + d` It opens a debugger on the code with the context at the start of the snippet.

![Debug it on Time now](Playground_debug_it.png)

> The Debugger is a tool that not only lets you inspect the run-time stack of your program when an error is raised, but it also enables you to interact with all of the objects in your application, including the source code. In many cases you can modify your source code from the debugger and continue executing. The debugger is especially effective as a tool to support test-first development in tandem with SUnit.

### Profile it
Profiles the code with the Pharo profile tool which shows how much time is spent for each message sent. See the page on [Profiling](Profiling.md).

### Code search
Offers several options provided by the System Browser, such as browsing the source code of an expression, searching for senders and implementors, and so on.

You can also use the playground for typing any text that you would like to remember, such as to-do lists or instructions for anyone who will use your image.

![Text on the playground](Playground_with_only_text.png)

## Some Advices

### Doing vs. Printing
The difference between these two actions is visual. Try to execute something like `1 + 5` with `Do it`. Maybe you think that nothing happened because there isn't a visual cue about the execution but in fact, something did happen. You sent the message `+` with argument `5` to the number `1`.

Now try to do it with `Print it`. The same will happen but you will now see the result printed on the side:

![Print the sum using the playground](Playground_print_sum.png)

That could be useful if you want to understand the result value.

## Advance usage

In this section, we will cover some advanced usages of the Playground.

![Overview of the Playground](Playground_overview.png)

The previous figure highlights the buttons of the playground and we will refer to these in this explanation.

1. The run button
2. The remote publishing button
3. The bindings table
4. The versions of the page
5. The pages history

Out of those, the simplest feature is the run button. It executes the whole content of the playground and opens an embedded inspector in the playground with the result of the last expression. It is the equivalent of selecting everything and using `Do it and go` (`cmd/ctrl + g`). The button is named *Do it all* since Pharo 13, and *Do it* before.

### Variables bindings

The playground is able to manage variables in two ways. The first way is the classic Smalltalk way of declaring temporary variables (`| varName |`) at the beginning of the playground and using them later.

Example:

```Smalltalk
| result |
result := 1 + 2.
result := result + 3.
```

These variables work like the temporary variables of methods. During the execution they will be initialized with nil. They will be used during the current execution and then they will be discarded.

> Note: If you select a piece of code to execute, do not forget to select the temporary variables declaration line.

The second way to manage variables in the playground is to use them without declaring them.

Example:

```Smalltalk
result := 1 + 2.
result := result + 3
```

By doing so, during its first use, the playground creates and initializes the new variable to nil, then stores it. This means that the variable will still exist and will still contain its value after the execution. If you execute the previous piece of code in a playground and then select `result` to inspect it, you will find the value `6`.

This feature is useful while playing with some code. For example, if you need to work on a model, instead of recreating the model at each run you can just initialize it one time and reuse the variable containing the model for the entire playground session.

If at some point you don't remember the content of some variables, you can find all the variables bound to the playground with the bindings button (3 on the previous overview screenshot). The window shows the variables on the left, and an inspector on the value of the selected variable on the right.

![Bindings of a playground](Playground_Image_Bindings.png)

The contextual menu of a variable allows you to remove its binding, or to move it between the *local* scope (this playground only) and the *shared* scope (all the playgrounds). Since Pharo 11, you can also remove all the bindings at once. Since Pharo 14, you can also add a binding or change its name and value.

### Remote publishing

In case you want to share some code with someone, the Playground includes a remote publishing service.

By clicking the button 2 from the overview screenshot previously displayed, you will publish the content of your playground on the website <http://ws.stfx.eu>, after a confirmation. The link to it is copied to your clipboard.

You can then share this link and everyone with it will be able to see the content of your playground. Do not publish passwords or private code.

### Get back previous playground contents

Whilst working, the playground automatically saves the code in a local file, a few seconds after each change. Using those saved files you have the ability to get back the code of a previously closed playground.

In order to get a previous playground back, you need to open a new playground and use button 5 from the overview, the *pages* button. The window shows the previous playgrounds, the most recent first, with a preview of the selected one. Double click on the one you want to get it back. The contextual menu also allows you to load it in a new playground.

![Pages of the playground](Playground_Image_Pages.png)

The playground also keeps the successive versions of the current page. Use button 4, the *versions* button, to browse them and adopt an old version.

### Give a name to a playground to get it back

The list of pages shows the first line of each playground. In order to recognize a playground easily once closed, begin it with a comment that gives its name:

```Smalltalk
"Load the model"
model := OrderedCollection new.
```

### Sharing playgrounds content in multiple local images

One last feature to highlight is the ability to share playground code between multiple local Pharo images.

We have seen in the previous sections that it is possible to get back the content of the previous playgrounds via the *pages* button. The content is stored in local files with the extension `.ph`, by default in the folder `pharo-local/play-cache` next to the image. In order to share the playgrounds through different images, they need to use the same folder to store their content.

You can select the folder by executing this code in each image:

```Smalltalk
Smalltalk tools workspace cacheDirectory: FileLocator home / 'my-playgrounds'
```

Since Pharo 11, you can also use the setting `Local Playground cache directory`, which can be found in the settings browser under `System`.
