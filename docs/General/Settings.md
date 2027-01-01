# Settings

A Pharo developer can define **settings** to give users a way to easily customise... well, anything really.
The advantages of using the settings framework of Pharo are:

- Users can change the value of any setting defined in the image with the **Settings Browser** window. No need to build a custom UI for it.
- It is easy to add settings to an already existing application. A setting is basically just a class variable (or an instance variable of a singleton object) whose value can be set from the Settings Browser.
- No dependency. Your application does not depend on the **Pharo Settings Framework**, and the Pharo Settings Framework does not depend on your application.

## The Settings Browser

The Settings Browser can be opened from the Pharo menu like this:  
![Open the Settings Browser](./Settings_Image_OpenSettingsBrowser.png)  
You can also open it with the shortcut `Meta+O, S` or by evaluating some code.

=== "Pharo 15"

    ```Smalltalk
    StSettingsBrowser open
    ```

    The groups of settings are on the left, and the settings of the selected group are on the right:

    ![The Settings Browser in Pharo 14](./Settings_Image_SettingsBrowser.png)

=== "Pharo 14"

    ```Smalltalk
    (StSettingsBrowser newApplication: StPharoApplication current) open
    ```

    The groups of settings are on the left, and the settings of the selected group are on the right:

    ![The Settings Browser in Pharo 14](./Settings_Image_SettingsBrowser.png)

=== "Pharo 9 to 13"

    ```Smalltalk
    SettingBrowser open
    ```

    The settings are displayed in one tree. Here, the "Appearance" group is expanded:

    ![The Settings Browser in Pharo 12](./Settings_Image_SettingsBrowser_Pharo12.png)

The other pictures of this page come from Pharo 14.

## Declaring a Setting

### As quick as possible
In this example, the main class of my application is `MyApplication`, the name of my setting is `mySetting`, and it is a boolean setting.

1. Create a `mySetting` class variable on the class `MyApplication`
```Smalltalk
Object << #MyApplication
	sharedVariables: { #mySetting };
	package: 'MyPack'
```
2. Create a getter and a setter method for it on the class, with a lazy initialisation in the getter
```Smalltalk
MyApplication class>>mySetting
	mySetting ifNil: [ mySetting := false ].
	^ mySetting
```
```Smalltalk
MyApplication class>>mySetting: aValue
	mySetting := aValue
```
3. Create a method on the `MyApplication` class, to declare the setting:
```Smalltalk
MyApplication class>>mySettingSettingsOn: aBuilder
	<systemsettings>
	(aBuilder setting: #mySetting)
		target: MyApplication;
		label: 'My Setting';
		description: 'A very important setting for my application'
```
4. Open the Settings Browser. Tada!
![MySetting](./Settings_Image_MySetting.png)

> In Pharo 15, a setting declared after the first opening of the Settings Browser does not appear, because the browser keeps its list of settings. To refresh this list, evaluate `StPharoApplication current removeProperty: #settingsTree` and open a new Settings Browser.

### WARNING!: Default value of a setting

**A setting variable must never be `nil`!**

To display a setting, the Settings Browser chooses a widget based on the value of the setting variable (boolean -> check box, colour -> colour-picker, integer -> text field...). If the variable of a setting is `nil`, the Settings Browser cannot choose a widget.

The preferred method of ensuring the setting variable is initialised is by setting a lazy initialisation in the accessor method. This is because it also covers the case where the user resets the setting to its default value in the Settings Browser (the variable is set to `nil` in this case).

If this is not possible, then a default value can be indicated in the setting declaration. Example:

=== "Pharo 15"

    ```Smalltalk
    (aBuilder setting: #caseSensitiveFinds)
    	defaultValue: true;
    	...
    ```

=== "Pharo 9 to 14"

    ```Smalltalk
    (aBuilder setting: #caseSensitiveFinds)
    	default: true;
    	...
    ```


### Elements of a Setting Declaration
Here is an example of a setting declaration. Below is a breakdown of its elements.
```Smalltalk
MyApplication class>>mySettingSettingsOn: aBuilder
	<systemsettings>
	(aBuilder setting: #mySetting)
		target: MyApplication;
		label: 'My Setting';
		description: 'A very important setting for my application'
```

#### Id of the setting (#mySetting)
The id of the setting. It is used to:

- compute the names of the getter/setter methods to call to change the setting
- for other settings to define this node as their parent in the settings tree (more on that later)

Example:
```Smalltalk
(aBuilder setting: #mySetting)
```  
In this example, the computed name of the getter method is `mySetting`. The computed name of the setter method is `mySetting:`.

#### Is it a setting or a group node? (setting:)
The settings are arranged as a tree. Some nodes show a value that can be changed (like the `#mySetting` we just defined): these are **settings nodes**. Other nodes are just there for organisation purposes: these are **group nodes**.

- Declaring a setting node:  
```Smalltalk
(aBuilder setting: #mySetting)
```  
Result:  
![MySetting](./Settings_Image_MySettingSettingNode.png)

- Declaring a group node:  
```Smalltalk
(aBuilder group: #mySetting)
```  
Result:  
![MySetting group node](./Settings_Image_MySettingGroupNode.png)

#### Where is the variable this setting affects? (target:)
- If the setting is a **class variable**, the **target** of this setting is the class on which the variable is defined. Example:
```Smalltalk
target: MyApplication;
```
- If the setting is an **instance variable of a singleton instance**, the **target** of the setting is the class of the Singleton, and its **targetSelector** is the name of the method to call on that class to get the singleton instance. Example:
```Smalltalk
target: MySingleton;
targetSelector: #getCurrentInstance;
```
In this example, when the settings framework will look for the variable holder, it will send `#getCurrentInstance` to `MySingleton`.

#### Label and Description (label: description:)
These should be self-explanatory from the pictures. Example:
```Smalltalk
label: 'My Setting';
description: 'A very important setting for my application';
```

> In older code, you will find `'My Setting' translated`. The message `translated` was there to translate the text into other languages. It is deprecated in Pharo 15.


#### Parent (parent:)
To declare a setting node as a child of another, set its parent property to the id of its parent node. Example: (imagine a group called `mySettingGroup` is defined elsewhere)
```Smalltalk
parentName: #mySettingGroup
```

> Older code uses `parent:` instead of `parentName:`. It is deprecated in Pharo 15.

Result:  
![Another setting node as parent](./Settings_Image_Parent.png)


### Other Features

#### Ordering settings
By default, sibling settings are sorted alphabetically (by label in Pharo 9 to 13, by id inside a group since Pharo 14). To change this, add `order:` (with a float or integer) to the declaration of the settings. Example:
```Smalltalk
(aBuilder group: #myFonts)
	label: 'My fonts';
	with: [
		(aBuilder setting: #defaultFont)
			order: 1;
			label: 'Default'.
		(aBuilder setting: #codeFont)
			order: 2;
			label: 'Code' ]
```

What happens to the settings without `order:` when some of their siblings have one depends on the version.

=== "Pharo 15"

    Inside a group, they keep their position in the declaration, around the settings with an order.

    Among the groups at the root of the tree, give an order to all of them or to none. A mix can raise an error when the Settings Browser opens, so avoid `order:` on your own root groups.

=== "Pharo 14"

    They count as if they had the order 1.

=== "Pharo 9 to 13"

    They come after the settings with an order, in alphabetical order.

In Pharo 9 to 13, you can also add `noOrdering` to the declaration of a group node, so that its children get ordered in the order in which they were declared. Since Pharo 14, this message has no effect. Example:
```Smalltalk
appearanceSettingsOn: aBuilder
	<systemsettings>
	(aBuilder group: #appearance)
		label: 'Appearance';
		noOrdering;
		with: [ ... ]
```

#### Declaring optional settings
Sometimes, some settings do not make sense in all situations. For example, a setting to ask for a second background colour only makes sense if the user selected a gradient as background.  

=== "Pharo 15"

    Declare a group with `isActive:`. A check box next to the name of the group reads and writes its value, with the getter and the setter named after the id of the group. The argument of `isActive:` is not the initial value: the getter gives it.

    ```Smalltalk
    (aBuilder group: #useGradient)
    	target: MyApplication;
    	label: 'Use a gradient';
    	isActive: false;
    	with: [
    		(aBuilder setting: #secondColor)
    			label: 'Second color' ]
    ```

    The settings of the group stay visible when it is not active.

=== "Pharo 9 to 14"

    Declare a boolean setting, and give it children.

    ```Smalltalk
    (aBuilder setting: #useGradient)
    	target: MyApplication;
    	label: 'Use a gradient';
    	with: [
    		(aBuilder setting: #secondColor)
    			label: 'Second color' ]
    ```

    In Pharo 9 to 13, the Settings Browser hides the children while their parent is `false`. In Pharo 14, they stay visible.


#### Declaring a tree of settings in one method
Use the method `with:` to nest setting declarations. Nested settings will have the setting they are nested in as parent. Example:

```Smalltalk
MyApplication class>>settingsOn: aBuilder
	<systemsettings>
	(aBuilder group: #myApplication)
		target: self;
		label: 'My Application';
		with: [
			(aBuilder setting: #formatCommentWithStatements)
				label: 'Format comment with statements'.
			(aBuilder setting: #indentString)
				label: 'Indent string' ]
```  
Result:  
![Nested Declaration Result](./Settings_Image_NestedDeclarationsResult.png)

#### Providing more precise value domains
By default, the possible value set of a preference is not restricted and is given by the actual type of the preference. For example, for a color preference, the widget allows you to choose whatever color. For a number, the widget allows the user to enter any number. But in some cases, only a particular set of values is desired. There are two ways to do this:

- Declaring a range setting
- Declaring a list of possible values

##### Declaring a range setting
1. use `range:` as the type of setting, instead of `setting:` or `group:`
2. set the `range:` property of the setting (for example: `range: (-5 to: 100)`)

Example:
```Smalltalk
MyApplication class>>screenMarginSettingsOn: aBuilder
	<systemsettings>
	(aBuilder range: #fullScreenMargin)
		target: MyApplication;
		parentName: #myApplication;
		label: 'Full screen margin';
		range: (-5 to: 100)
```

Result:  
![Range Setting](./Settings_Image_RangeSetting.png)

The widget depends on the version: a slider in Pharo 9 to 13, a number field in Pharo 14 and a drop-down list in Pharo 15.

##### Declaring a list of possible values
1. use `pickOne:` as the type of setting, instead of `setting:` or `group:`
2. set the `domainValues:` property of the setting to the list of possible values (for example: `domainValues: #( #'Reverse Stagger' #Cascade #Standard )`)

Example:
```Smalltalk
MyApplication class>>positionStrategySettingsOn: aBuilder
	<systemsettings>
	(aBuilder pickOne: #positionStrategy)
		target: MyApplication;
		parentName: #myApplication;
		label: 'Window position strategy';
		domainValues: #( #'Reverse Stagger' #Cascade #Standard )
```

Result:  
![List of Possible Values](./Settings_Image_ListOfPossibleValues.png)

For `domainValues:`, you can provide a list of **associations** instead of a list of values. In the Settings Browser, the user will select a value among the keys of these associations, but the setting variable will actually be set to the value corresponding to the selected key, not to the key itself.

Example:  
```Smalltalk
domainValues: { ('Big' -> 25). ('Medium' -> 12). ('Small' -> 5) }
```  
Result:  
In the Settings Browser, the user will choose between "Big", "Medium" and "Small", but the variable corresponding to the setting will actually be set to 25, 12 or 5 respectively.

The list of possible values **does not have to be static**. You can declare a piece of code that computes the list. It will be executed every time the list of settings is built: at each opening of the Settings Browser in Pharo 9 to 14, and only at the first one in Pharo 15.

Example:
```Smalltalk
domainValues: (UITheme allThemeClasses collect: [ :themeClass | themeClass themeName -> themeClass ])
```

#### Launching a script
Imagine that you want to launch an external configuration tool or that you want to allow one to configure the system or a particular package with the help of a script. In such a case you can declare a *launcher*. A launcher is shown with a label as a regular setting except that no value is to be entered for it. Instead, a button is integrated in the Settings Browser and clicking on it launches an associated script.

=== "Pharo 13 and later"

    Use `button:`. Its argument is the message to send to the target when the user clicks on the button.

    ```Smalltalk
    (aBuilder button: #updateFonts)
    	target: MyApplication;
    	parentName: #myApplication;
    	label: 'Update fonts from system';
    	buttonLabel: 'Update'
    ```

    ![Launching a Script](./Settings_Image_LaunchingAScript.png)

=== "Pharo 9 to 12"

    Use `launcher:`, and give the code to execute to `script:`. The button is always labelled *Launch*.

    ```Smalltalk
    (aBuilder launcher: #updateFonts)
    	target: MyApplication;
    	parentName: #myApplication;
    	label: 'Update fonts from system';
    	script: [ MyApplication updateFonts ]
    ```

    ![Launching a Script in Pharo 12](./Settings_Image_LaunchingAScript_Pharo12.png)

#### Start-up actions management

Even if the Settings Browser is easy to use, it may be tedious to set up your own preferences each time you start working with a new image. To avoid this, the Settings Browser can store the values of the settings on the disk: click on *Export* in Pharo 14 and later, or on *Store Settings* in Pharo 9 to 13. The button *Load* (*Load Settings* in Pharo 9 to 13) reads them back.

The settings are stored in the file `system-settings.ston` of the preferences folder of your Pharo version. To get this folder, evaluate:
```Smalltalk
StartupPreferencesLoader preferencesVersionFolder
```
Pharo also loads this file by itself when an image starts on a computer for the first time.

#### Extending the Settings Browser

The Settings Browser is by default able to manage simple preference types. These default possibilities are generally enough. But there are some situations where it can be very helpful to be able to handle more complex preference values.  
In such a case, you can define the widget of a new type of value.

=== "Pharo 14 and later"

    Implement `asSettingPresenter: aSetting owner: aPresenter` on the class of the value. It answers a Spec presenter. See the implementation of `Boolean` or `Color` for an example.

=== "Pharo 9 to 13"

    Implement `settingInputWidgetForNode: aSettingNode` on the class side of the class of the value. It answers a morph. See the implementation of `Boolean class` or `Color class` for an example.

*The section 5.8 "Extending the Settings Browser" of the [Deep Into Pharo book](http://books.pharo.org/deep-into-pharo/) gives a full example for the oldest versions.*

## Credits
Thomas Dupriez.  
This page is based on chapter 5 of the [Deep Into Pharo book](http://books.pharo.org/deep-into-pharo/): The Settings Framework  