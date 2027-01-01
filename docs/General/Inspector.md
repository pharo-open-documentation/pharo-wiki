# Inspector

The Inspector is a tool that is used to look at an object. In Pharo, inspecting an object means opening this tool. It allows one to navigate the object structure and look at the state of the variables, but can show other information.

You can inspect the result of an execution by selecting the code and using the shortcut `cmd/ctrl + i` or *Inspect it* in the contextual menu. This will execute the code and open an inspector on the result.

The [🐥 Learn Keyboard Shortcuts \[W1-Live D\]](https://www.youtube.com/watch?v=7YTsys2qxMU&list=PL2okA_2qDJ-kCHVcNXdO5wsUZJCY31zwf&index=10&t=133s) video from the [Pharo MOOC](https://mooc.pharo.org/) demonstrates how to open it.

By inspecting `1/3` we get the following inspector:

![Raw tab](Inspector_raw_tab.png)

## A first look at the inspector

![Raw tab areas](Inspector_raw_tab_areas.png)

The three framed areas in the previous picture are:

1. This text starts with the **class** of the inspected object. Here we have an instance of Fraction.
2. This is the raw view of the object. It shows the internal state of the object. Here the fraction has a `numerator` instance variable holding the value 1, and a `denominator` instance variable holding the value 3.
3. This last area is the evaluator. In this area you can write expressions and evaluate them like you would do it in the playground. In a given evaluator, `self` is referring to the inspected object. This can be seen in the raw view above the evaluator showing the value of the `self` variable.

The raw view is a tree list. When you see a small grey triangle on the left side, by clicking it you can unfold the state of the object inside the instance variable.
By clicking on an instance variable you can also open a new inspector pane.

This is recursive: if you click on more variables, more panes will open. By default only the last two panes are visible at any time. You can use the small rectangles at the bottom of the window to navigate in the opened panes. You can also choose how many panes are shown at the same time and which ones.

Here is a small demonstration:

![Navigating in the inspector](Inspector_pane_navigation.gif)

## The pane tool bar

Each inspector pane has a toolbar.

=== "Pharo 12 and later"

    ![Toolbar of a pane in Pharo 14](Inspector_pane_toolbar.png)

    - The **three dots** button is related to object-centric debugging. It allows one to put debug points on the state access of this specific object: *Break on read*, *Break on write* and *Break on state access* stop the execution, while *Watch read*, *Watch write* and *Watch state access* save the values that are read or written. They apply to the selected instance variable, or to all of them if none is selected.
    - The **bug** button (*Set Scope*) allows one to select an existing debug point and to restrict it to this object.
    - The **circling arrows** button allows one to refresh the current view of the object. Fields of an object are not updated live, so if the object is modified from elsewhere, the new values will only show if the refresh button is used.
    - The **green glasses** button opens another inspector window on the current object.
    - The **last** button opens a browser on the class of the inspected object. It can be used to check for available methods to use in the evaluator.

    Use *Debug > Debug Point Browser* in the menubar to list, disable or remove the debug points. Pharo 12 and 13 still have a `Breakpoints` tab, but it does not list them.

=== "Pharo 9 to 11"

    ![Toolbar of a pane in Pharo 11](Inspector_Image_PaneToolbar_Pharo11.png)

    - The **three dots** button is related to object-centric debugging. It allows one to put breakpoints on the state access of this specific object: *Halt on read*, *Halt on write* and *Halt on state access*. They apply to the selected instance variable, or to all of them if none is selected.
    - The **circling arrows** button allows one to refresh the current view of the object. Fields of an object are not updated live, so if the object is modified from elsewhere, the new values will only show if the refresh button is used.
    - The **green glasses** button opens another inspector window on the current object.
    - The **last** button opens a browser on the class of the inspected object. It can be used to check for available methods to use in the evaluator.

    The following animation shows how to put a breakpoint on writing an instance variable, the `Breakpoints` tab listing breakpoints on the current object and how to deactivate one:

    ![Breakpoints](Inspector_breakpoints.gif)

## The Meta tab : searching for methods and class hierarchy

The `Meta` tab is the last one that is available on most objects.
On the left it shows the class hierarchy of the current object's class and on the right the methods available. Clicking on parent classes in the hierarchy will show methods implemented in this class on the right. Selecting a method will display its source code at the bottom of the tab.

![Meta tab](Inspector_meta_tab.png)

## Creating custom tabs

If you used the inspector a bit, you might have noticed that some objects have additional tabs showing up in the inspector.
For example the first tab of integers, and of floats since Pharo 11, shows different representations of the number:

![Inspecting numbers](Inspector_numbers_tabs.png)

Another example is the `FileReference` class. When a file reference is inspected, according to the type of the file, different tabs show up with relevant information.

Creating a new tab requires being able to build UI elements called presenters with Spec 2. For more explanation on how to build Spec 2 presenters, please see the [Spec 2 documentation](https://github.com/SquareBracketAssociates/BuildingApplicationWithSpec2/tree/master).

For people building visualisations, [Roassal 3](https://github.com/ObjectProfile/Roassal3) visualisations can be embedded in a Spec 2 presenter. Since Pharo 12, this is done by sending the `asPresenter` message to a canvas (`RSCanvas`) or a chart.

The following sections will explain how to add a few additional tabs to instances of `OrderedCollection`. This class already has a custom tab showing the list of its items which is defined by its superclass `Collection`.

### Adding a tab with text

Let's add a first tab containing a text describing the first element of the collection. Define the following method:

```Smalltalk
OrderedCollection >> inspectionFirstElement: aBuilder

	<inspectorPresentationOrder: 1 title: 'First Element'>
	^ aBuilder newText
		  text: 'The first element is ' , self first asString;
		  beNotEditable;
		  yourself
```

`<inspectorPresentationOrder: 1 title: 'First Element'>` is a pragma that is detected when creating an inspector on an object. When creating an inspector on an instance of `OrderedCollection`, this method will now be used to generate a tab. The title of the tab will be `First Element`, it will be in position 1 in the order of tabs.

The content of the tab is returned by the method. The argument is a builder that creates the presenters. Here we are creating a text presenter with the content we want and we specify it should not be editable. For other presenters than the basic ones, use `aBuilder instantiate: MyPresenter` or `aBuilder instantiate: MyPresenter on: aModel`.

> In Pharo 9 to 12, the method can also have no argument and create its presenters directly, for example with `SpTextPresenter new`. This is not supported anymore since Pharo 13: the tab shows an error. The builder works in all the versions.

This gives us the following result:

![First element tab](Inspector_expension_first_element.png)

We notice that our new tab is in second position. This is because in `Collection >> inspectionItems:` (the method defining the Items tab) the order parameter is 0.

### Adding a tab with a table and conditions on when to display it

Let's create a new tab that will display a table only when the collection contains only numbers. It will show each number and the results of 2 times that number.

First let's create the tab with the table:

```Smalltalk
OrderedCollection >> inspectionMultipliedByTwo: aBuilder

	<inspectorPresentationOrder: 10 title: 'Multiply by 2'>
	^ aBuilder newTable
		  addColumn: ((SpStringTableColumn title: 'Item' evaluated: #yourself)
				   width: 50;
				   yourself);
		  addColumn: (SpStringTableColumn title: 'Multiply by 2' evaluated: [ :number | number * 2 ]);
		  items: self;
		  beResizable;
		  yourself
```

If we inspect a collection of numbers we get the following tab:

![Multiplied by 2 tab](Inspector_expension_multiplied_by_two.png)

However if the collection contains elements that are not numbers, the tab crashes and looks like a red rectangle. By defining a method with the name `<name of the method defining the tab>Context:` (without the `:` of the builder) we can specify when we want to activate a given tab.
For example:

```Smalltalk
OrderedCollection >> containsOnlyNumbers

	^ self allSatisfy: [ :each | each isNumber ]
```

```Smalltalk
OrderedCollection >> inspectionMultipliedByTwoContext: aContext

	^ aContext active: self containsOnlyNumbers
```

This ensures that the tab will be displayed only when there are only numbers in the collection.

## Adding a raw view of a specific element of the collection and removing the evaluator

We can also add a tab showing the raw view of the max value:

=== "Pharo 12 and later"

    ```Smalltalk
    OrderedCollection >> inspectionMaxValue: aBuilder

    	<inspectorPresentationOrder: 5 title: 'Max Value'>
    	^ aBuilder instantiate: StRawInspectionPresenter on: self max
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    OrderedCollection >> inspectionMaxValue: aBuilder

    	<inspectorPresentationOrder: 5 title: 'Max Value'>
    	^ aBuilder instantiate: StRawInspection on: self max
    ```

```Smalltalk
OrderedCollection >> inspectionMaxValueContext: aContext

	^ aContext active: self containsOnlyNumbers
```

![Inspect max value tab](Inspector_expension_max.png)

However, the `self` of the evaluator is the collection and not the `self` shown in the max value tab, which is confusing, so we will hide the evaluator.

```Smalltalk
OrderedCollection >> inspectionMaxValueContext: aContext

	aContext withoutEvaluator.
	^ aContext active: self containsOnlyNumbers
```

By reinspecting the same collection we get:

![Removing the evaluator](Inspector_expension_max_without_evaluator.png)

### How to add Roassal charts ?

As said above, Roassal allows one to build visualisations.
The library includes some common graphs like the histogram for example.
Let's add a histogram of the values if there are only numbers in the collection:

=== "Pharo 12 and later"

    ```Smalltalk
    OrderedCollection >> inspectionHistogram: aBuilder

    	<inspectorPresentationOrder: -1 title: 'Histogram'>
    	^ (RSHistogramPlot new x: self) asPresenter
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    OrderedCollection >> inspectionHistogram: aBuilder

    	<inspectorPresentationOrder: -1 title: 'Histogram'>
    	| chart |
    	chart := RSChart new.
    	chart
    		addPlot: (RSHistogramPlot new x: self);
    		addDecoration: RSVerticalTick new;
    		addDecoration: RSHorizontalTick new;
    		build.
    	^ SpRoassal3InspectorPresenter new
    		  canvas: chart canvas;
    		  yourself
    ```

```Smalltalk
OrderedCollection >> inspectionHistogramContext: aContext

	aContext withoutEvaluator.
	^ aContext active: self containsOnlyNumbers
```

By inspecting `{ 1 . 1 . 3 . 2 . 5 . 2 . 2 . 1 . 9 . 3 . 2 . 2 . 5 . 7 . 7 . 8 } asOrderedCollection` we get:

![Histogram tab](Inspector_expension_histogram.png)
