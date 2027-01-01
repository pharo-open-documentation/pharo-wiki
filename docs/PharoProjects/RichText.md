# Rich text in Pharo

A `Text` object models rich text. That is to say text that can be stylised with **bold**, *italics*, colors, different fonts and a few other things. The class `Text` is one of the really ancient classes in Smalltalk.

## Quickstart
Here is a quick example illustrating how attributes can be added to a `Text` object to create rich text in Pharo:

```Smalltalk
| text |
text := 'Hello World!' asText.
text
	addAttribute: TextEmphasis italic from: 7 to: 11;
	addAttribute: TextEmphasis struckOut from: 7 to: 11;
	addAttribute: (TextColor color: Color red) from: 7 to: 11;
	addAttribute: (TextColor color: Color green) from: 12 to: 12.
```

## Display a text
The quickest way to see the result is to inspect the text: the *Text* tab of the inspector shows it with its style.
Since Pharo 11, this tab ignores the fonts, and another tab, *RichText*, shows all the attributes.

To show it in the world, use a `RubScrolledTextMorph`. It works in all versions:

```Smalltalk
RubScrolledTextMorph new
	setText: text;
	extent: 400 @ 200;
	openInWorld.
```

In a Spec user interface, the presenter to use depends on the version:

=== "Pharo 11 and later"

    `MicTextPresenter` displays a text that the user cannot edit, with all its attributes:

    ```Smalltalk
    MicTextPresenter new
    	text: text;
    	open.
    ```

    Since Pharo 12, `SpTextPresenter` also displays the style of an editable text, but it ignores the attributes that change the font. In Pharo 11, it shows the plain text only.

=== "Pharo 9 and 10"

    `SpTextPresenter` shows the plain text only. Put a `RubScrolledTextMorph` in a `SpMorphPresenter` instead:

    ```Smalltalk
    SpMorphPresenter new
    	morph: (RubScrolledTextMorph new setText: text; yourself);
    	openWithSpec.
    ```

    In Pharo 10, use `open` because `openWithSpec` is deprecated.

Since Pharo 10, it is also possible to create a text from Microdown, the markup language of the comments of Pharo:

```Smalltalk
Microdown asRichText: 'Some **bold** and _italic_ text'.
```

## TextEmphasis
The class `TextEmphasis` defines a set of simple (no font change) changes you can do. See the class side of `TextEmphasis` for the supported styles of emphasis.

It is possible to overlap the different emphasis styles:

```Smalltalk
| text |
text := 'Hello World!' asText.
text
	addAttribute: TextEmphasis italic from: 7 to: 11;
	addAttribute: TextEmphasis struckOut from: 7 to: 11.
```

## Colors
Colored text is done as shown below. Examine the class `Color` for other colors.

```Smalltalk
| text |
text := 'Hello World!' asText.
text
	addAttribute: (TextColor color: Color red) from: 7 to: 11;
	addAttribute: (TextColor color: Color green) from: 12 to: 12.
```

## Different fonts
Loading and managing fonts is an issue in itself.

You can see which bitmap fonts you have available in your image using `StrikeFont actualFamilyNames`. In Pharo 9 to 15, they are `Bitmap DejaVu Sans`, `Bitmap Source Code Pro` and `Bitmap Source Sans Pro`.

You need to turn the font into a text attribute:

```Smalltalk
| largeAttribute |
largeAttribute := TextFontReference
		toFont:
			(StrikeFont
				familyName: 'Bitmap Source Sans Pro'
				pointSize: 20).
'My larger text' asText addAttribute: largeAttribute from: 4 to: 9.
```

This should give you 'My larger text' with 'larger' being in font size 20 and in the 'Bitmap Source Sans Pro' font.

The other fonts, such as `Source Sans Pro` and `Source Code Pro` which are the default fonts of Pharo, are TrueType fonts. `FreeTypeFontProvider current families keys` gives their names. To use one of them, create a `LogicalFont`:

```Smalltalk
TextFontReference toFont: (LogicalFont familyName: 'Source Code Pro' pointSize: 20).
```

> Note:
> If there is no font with this name, no error is raised: the text is displayed with the default font.

## Clickable text
It is possible to make text do stuff when clicked. This is obviously a huge area. One simple example is:

```Smalltalk
| textAction |
textAction := TextAction new
	actOnClickBlock: [ Transcript nextPutAll: 'action clicked'; cr; endEntry ].
'My action text' asText addAttribute: textAction from: 4 to: 9.
```

## Inline images
It is possible to insert images into text. It is done using a `TextAnchor` attribute which can only be put on the text obtained using the expression `(String value: 1) asText`. The following example illustrates this:

```Smalltalk
| anchoredImage |
anchoredImage := (String value: 1) asText
	addAttribute: (TextAnchor new anchoredMorph: PolymorphSystemSettings pharoLogoForm).

'Line before image\' withCRs asText, anchoredImage, '\Line after image' withCRs asText.
```

There are further examples in the class comment of `TextAnchor`.

> Note:
> The inline images rely on the Morphic system. It is possible to give a morph instead of an image to `anchoredMorph:`, but not all morphs seem to be able to be inlined in text in Pharo, and in Pharo 9 a `RubScrolledTextMorph` leaves an empty space instead of the morph.
> 
> In addition, you will most likely get the best results if you put images larger than the font size on a line by themselves. The class comment of `TextAnchor` has an example of inlining a small icon.
