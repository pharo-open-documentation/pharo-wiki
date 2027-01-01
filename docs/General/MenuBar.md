# Menubar and World menu

In Pharo, tools are opened and actions are executed from a Menubar (at the top of the screen) and a WorldMenu (which appears on a left click on the background).
Both show the same entries.

This page documents some aspects of those features.

![The menubar and the world menu in Pharo 14](./MenuBar_Image_WhatIsMenuBarAndWorldMenu.png)

## Disable the Menubar/WorldMenu

In some cases, we want to hide the menubar and/or the world menu. For example, when releasing a new version of a project to deploy, the development tools need to be hidden.

It is possible to do that with some settings.

**Disable Menubar**

This option is named `Show menubar` in the settings browser and is equivalent to executing:

```Smalltalk
MenubarMorph showMenubar: false
```

**Disable the WorldMenu**

This option is named `Show world menu` in the settings browser and is equivalent to executing:

```Smalltalk
PasteUpMorph shouldShowWorldMenu: false
```

**Disable WorldMenu and Menubar**

To disable both the menubar and the world menu it is possible to disable each of them individually, or to empty the setting `World menu pragma`. Programmatically, it can be done this way:

```Smalltalk
WorldState desktopMenuPragmaKeyword: ''.
MenubarMorph reset
```

The menubar is not updated when the setting changes, so it needs to be reset. To get the default menus back, execute the same code with `'worldMenu'` as parameter.

## Add your own entries

It is possible to add entries to the world menu and menu bar.

To build the menu, Pharo uses a [pragma](Pragmas.md) mechanism. Each class method containing a pragma `<worldMenu>` is executed with a menu builder as parameter. The method should then configure the builder to add the needed entries.

> The menubar is rebuilt each time such a method is compiled. In Pharo 14 and 15, this happens too early for a new or changed method, and its entry is missing in the menubar. Execute `MenubarMorph reset` to update the menubar. The world menu is always up to date.

### Add a simple entry

To add a simple entry, one needs to create and configure a new item in the builder.

Here is a minimal example of a new entry toggling the setting `Flash damaged morphic region`:

```Smalltalk
MyClass class>>toggleDamageFlashWorldMenuOn: aBuilder
	<worldMenu>
	(aBuilder item: #ToggleDamageFlash)
		action: [ WorldState debugShowDamage: WorldState debugShowDamage not ]
```

Then multiple things can be configured:

- `order:` : Takes a number as parameter. The entries are sorted from the lowest to the highest number.
- `help:` : Takes a string as parameter and displays it as a tooltip when the mouse stays over the menu entry.
- `iconName:` : Takes a symbol as parameter and displays the icon of this name next to the menu entry (see [how to browse all available icons](CoolSnippets.md#browse-all-available-icons)).
- `icon:` : Takes a `Form` as parameter and displays it next to the menu entry.
- `label:` : Takes a string as parameter and displays it as the text of the menu entry, instead of the item name.
- `action:` : Takes a block as parameter and executes it when the entry is clicked.
- `withSeparatorAfter` : Adds a separator in the UI after this entry.

```Smalltalk
toggleDamageFlashWorldMenuOn: aBuilder
	<worldMenu>
	(aBuilder item: #ToggleDamageFlash)
		order: 10;
		help: 'Flash the regions of the screen that are redrawn';
		iconName: #tools;
		label: 'Toggle damage flash';
		action: [ WorldState debugShowDamage: WorldState debugShowDamage not ];
		withSeparatorAfter
```

### Add a sub menu

It is possible to have submenus in the Menubar. This can be achieved in two ways.

The first way is to create a new menu and add the children in a `#with:` block.

Example:

```Smalltalk
extensionsWorldMenuOn: aBuilder
	<worldMenu>
	(aBuilder item: #Extensions)
		order: 5;
		iconName: #add;
		with: [ (aBuilder item: #ToggleDamageFlash)
				order: 10;
				help: 'Flash the regions of the screen that are redrawn';
				iconName: #tools;
				label: 'Toggle damage flash';
				action: [ WorldState debugShowDamage: WorldState debugShowDamage not ];
				withSeparatorAfter ]
```

The second way is to define the submenus in a different place and to use the `#parent:` method to link it to its menu.

Example:

```Smalltalk
extensionsWorldMenuOn: aBuilder
	<worldMenu>
	(aBuilder item: #Extensions)
		order: 5;
		iconName: #add
```

```Smalltalk
toggleDamageFlashWorldMenuOn: aBuilder
	<worldMenu>
	(aBuilder item: #ToggleDamageFlash)
		parent: #Extensions;
		order: 10;
		help: 'Flash the regions of the screen that are redrawn';
		iconName: #tools;
		label: 'Toggle damage flash';
		action: [ WorldState debugShowDamage: WorldState debugShowDamage not ];
		withSeparatorAfter
```

## Change the menu

It is also possible to totally change the Menubar and WorldMenu in case you do not like the current one, or if you want to create a menu for your application. 

In order to do so, you need to choose your own pragma by executing this code:

```Smalltalk
WorldState desktopMenuPragmaKeyword: 'myOwnMenu'.
MenubarMorph reset
```

Then you can follow the previous section, replacing the `<worldMenu>` pragma by `<myOwnMenu>` in the examples.
The menubar is rebuilt automatically only for methods with the pragma `<worldMenu>`. With your own pragma, execute `MenubarMorph reset` after each change.
