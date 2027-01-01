# Morphic's Layouts

The Morphic Library of Pharo is a low level UI framework. This page aims at describing how to layout morphs together.
Its examples give the same result in all the versions from Pharo 9 to Pharo 15.

Note that `addMorph:` adds a morph in front of the other submorphs, so the last morph added is the first one that the layout places.
Use `addMorphBack:` to keep the order in which the morphs are added.

## Row layout

This layout displays a morph's submorphs horizontally aligned.
By default, the submorphs start at the left side of the morph and are centered vertically.
With this layout, the submorphs are displayed in an array, which associates each submorph with a cell.
The height of a cell is the height of the morph. Its width is the width of the submorph displayed in this cell.
We can modify the display of the submorphs with several attributes, set on the morph which has the layout:

- `cellPositioning`: the position of a submorph in its cell. It takes several values: `#center` (the default), `#topLeft`, `#topCenter`, `#topRight`, `#leftCenter`, `#rightCenter`, `#bottomLeft`, `#bottomCenter`, `#bottomRight`.
- `cellInset`: sets a space between the cells of the morph. It takes a number.
- `extent`: sets the size of the morph. It takes a point.

Two other attributes modify the size of a morph, and can be set on the morph which has the layout or on its submorphs:

- `hResizing`: allows to modify a morph horizontally. It takes several values: `#shrinkWrap`, `#spaceFill`, `#rigid`.
    - `#rigid` does not resize the morph. It is the default value.
    - `#shrinkWrap` resizes the morph to fit its submorphs.
    - `#spaceFill` resizes the morph to fill the empty space of its owner.
- `vResizing`: allows to modify a morph vertically. It takes the same values as `hResizing`.

Example 1 : Row layout with two morphs

![Row layout with two morphs](layout_screenshot/RowLayoutExampleWithTwoMorph.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: RowLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 2 : Row layout with three morphs

![Row layout with three morphs](layout_screenshot/RowLayoutExampleWithThreeMorph.png)
```Smalltalk
| m1 m2 m3 m4 |
m1 := Morph new layoutPolicy: RowLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow.
m4 := Morph new color: Color purple.
m1 addMorph: m2.
m1 addMorph: m3.
m1 addMorph: m4.
m1 openInWorld.
```

Example 3 : Row layout with two morphs with cellPositioning : bottomLeft

![Row layout with two morphs with cellPositioning bottomLeft](layout_screenshot/RowLayoutExampleWithTwoMorphCellPositionBottomLeft.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new color: Color blue; layoutPolicy: RowLayout new; extent: 200 @ 200; cellPositioning: #bottomLeft; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 4 : Row layout with two morphs with cellPositioning : center

![Row layout with two morphs with cellPositioning center](layout_screenshot/RowLayoutExampleWithTwoMorphCellPositionCenter.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new color: Color blue; layoutPolicy: RowLayout new; extent: 200 @ 200; cellPositioning: #center; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 5 : Row layout example with two morphs with cellPositioning : topLeft

![Row layout example with two morphs with cellPositioning topLeft](layout_screenshot/RowLayoutExampleWithTwoMorphCellPositionTopLeft.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new color: Color blue; layoutPolicy: RowLayout new; extent: 200 @ 200; cellPositioning: #topLeft; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 6 : Row layout with hResizing and vResizing : spaceFill

![Row layout with hResizing and vResizing spaceFill](layout_screenshot/RowLayoutwithvResizingAndhResizingAtSpacefillForOneMorph.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: RowLayout new; yourself.
m1 extent: 250 @ 250.
m2 := Morph new color: Color green.
m3 := Morph new color: Color purple.
m2 vResizing: #spaceFill.
m2 hResizing: #spaceFill.
m3 extent: 100 @ 100.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 7 : Row layout with hResizing and vResizing : shrinkWrap

The height of the morph does not always fit its submorphs, as in this picture, because a row layout centers them vertically before the morph is resized. Use `cellPositioning: #topLeft`, or a table layout with `listDirection: #leftToRight`, to get a morph that fits them exactly.

![Row layout with hResizing and vResizing shrinkWrap](layout_screenshot/RowLayoutwithvResizingAndhResizingAtshrinkWrap.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: RowLayout new; yourself.
m1 vResizing: #shrinkWrap.
m1 hResizing: #shrinkWrap.
m1 extent: 250 @ 250.
m2 := Morph new color: Color green.
m3 := Morph new color: Color purple.

m3 extent: 100 @ 100.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

## Table Layout

This layout displays the submorphs in a column by default. Use `listDirection: #leftToRight` to display them in a row, and `wrapDirection:` to continue in a new row or column when there is no more space.
In addition to the attributes of the row layout, it uses:

- `listCentering`: the position of the submorphs along the direction of the list (vertically for a column). It takes several values: `#topLeft` (the default), `#center`, `#bottomRight`, `#justified`.
- `wrapCentering`: the position of the submorphs along the other direction (horizontally for a column). It takes the same values.
- `layoutInset`: sets a space between the border of the morph and its submorphs.

The layout is processed like this:

For computing the new layout for the children of any morph, we start with an initial rectangle which is provided as a reference.

Step 1: The first step of this layout computation is to compute the minimum extent each of our children can have. The minimum extent is mapped through both the local layout frame of the morph (for relative positioning) and the global layout frame (for insets, such as cursor indication) to obtain the minimal size required for each cell.

Step 2: Based on the cell sizes, the number of cells we can put into each row and column is computed. For equal spacing, the maximum size of the cells is taken into account here.

Step 3: Based on the row/column sizes, we compute the extra space which should be added to each row/column. For:

- `#topLeft` - we add all extra space at the end
- `#bottomRight` - we add all extra space at the start
- `#center` - we add 1/2 of the extra space at the start and at the end
- `#justified` - we distribute the space evenly between the morphs

> NOTE: If any `#spaceFill` morphs are encountered during this step, `#justified` is implied and the space is exclusively and equally distributed between those `#spaceFill` morphs.

Step 4: The morphs are placed in the computed cells and the extra space is distributed as necessary. Placing the submorphs is done by mapping through the global and the local layout frame as requested.

Here is a summary of the algorithm.

Start point: the new bounds of the morph.

1. For each submorph, compute the minimum extent
    - if there is a global layout frame, inset in the global layout frame
    - if there is a local layout frame, inset in the local layout frame
2. Compute the number of morphs per row/column, and the width and height of each row/column
    - if equal spacing, based on the maximum size
3. Compute the extra space per row/column
    - if centering is `#justified`, distribute the space equally
    - if centering is `#topLeft`, add the extra space at the end
    - if centering is `#bottomRight`, add the extra space at the start
    - if centering is `#center`, add 1/2 of the extra space at the start and at the end
4. Place the morphs in the appropriate cells
    - if there is a global layout frame, inset in the global layout frame
    - if there is a local layout frame, inset in the local layout frame

Example 1 : Table layout with two morphs

![Table layout with two morphs](layout_screenshot/TableLayoutExampleWithTwoMorph.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 2 : Table layout with three morphs

![Table layout with three morphs](layout_screenshot/TableLayoutExampleWithThreeMorph.png)
```Smalltalk
| m1 m2 m3 m4 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow.
m4 := Morph new color: Color purple.
m1 addMorph: m2.
m1 addMorph: m3.
m1 addMorph: m4.
m1 openInWorld.
```

Example 3 : Table layout with two morphs with cellPositioning : center

![Table layout with two morphs with cellPositioning center](layout_screenshot/TableLayoutExampleWithTwoMorphWithCenteringMorph.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new color: Color blue; layoutPolicy: TableLayout new; extent: 200 @ 200; cellPositioning: #center; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 4 : Table layout with two morphs with cellPositioning : topLeft

![Table layout with two morphs with cellPositioning topLeft](layout_screenshot/TableLayoutExampleWithTwoMorphWithTopLeftMorph.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new color: Color blue; layoutPolicy: TableLayout new; extent: 200 @ 200; cellPositioning: #topLeft; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 5 : Table layout with two morphs with cellPositioning : topRight

![Table layout with two morphs with cellPositioning topRight](layout_screenshot/TableLayoutExampleWithTwoMorphWithTopRightMorph.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new color: Color blue; layoutPolicy: TableLayout new; extent: 200 @ 200; cellPositioning: #topRight; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 6 : Table layout with vResizing and hResizing : shrinkWrap.

![Table layout with vResizing and hResizing shrinkWrap](layout_screenshot/TableLayoutWithverticalandHorizontalShrinkwrapResizing.png)
```Smalltalk
| m1 m2 m3 m4 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m1 vResizing: #shrinkWrap.
m1 hResizing: #shrinkWrap.
m1 extent: 1500 @ 1500.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow.
m4 := Morph new color: Color purple.
m4 extent: 100 @ 100.
m1 addMorph: m2.
m1 addMorph: m3.
m1 addMorph: m4.
m1 openInWorld.
```

Example 7 : Table layout with vResizing and hResizing : spaceFill

![Table layout with vResizing and hResizing spaceFill](layout_screenshot/TableLayoutWithVResizingAndhResizingAsSpacefill.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m1 extent: 250 @ 250.
m2 := Morph new color: Color green.
m3 := Morph new color: Color purple.
m2 vResizing: #spaceFill.
m2 hResizing: #spaceFill.
m3 extent: 100 @ 100.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 8 : Table layout with wrapCentering : center

![Table layout with wrapCentering center](layout_screenshot/TableLayoutWithWrapCenteringCenter.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; layoutPolicy: TableLayout new; yourself.
m1 extent: 200 @ 200.
m1 wrapCentering: #center.
m1 addMorph: m2.
m3 extent: 100 @ 100.
m1 addMorph: m3.
m1 openInWorld.
```

Example 9 : Table layout with wrapCentering : bottomRight

![Table layout with wrapCentering bottomRight](layout_screenshot/TableLayoutWithWrapCenteringbottomRight.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; layoutPolicy: TableLayout new; yourself.
m1 extent: 200 @ 200.
m1 wrapCentering: #bottomRight.
m1 addMorph: m2.
m3 extent: 100 @ 100.
m1 addMorph: m3.
m1 openInWorld.
```

Example 10 : Table layout with wrapCentering : topLeft

![Table layout with wrapCentering topLeft](layout_screenshot/TableLayoutWithWrapCenteringtopLeft.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: TableLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; layoutPolicy: TableLayout new; yourself.
m1 extent: 200 @ 200.
m1 wrapCentering: #topLeft.
m1 addMorph: m2.
m3 extent: 100 @ 100.
m1 addMorph: m3.
m1 openInWorld.
```

## Stack Layout

This layout stacks the submorphs on top of each other, at the center of the morph by default.
It can be a problem if the submorph at the front is bigger than the others, because it hides them.
The morph in front is the last one added with `addMorph:`.
It takes several attributes but the most relevant ones are:

- `cellPositioning`
- `extent`

`cellPositioning` sets the point of reference used to place the submorphs. For example, if the value is `#center`, the submorphs are centered in the morph. If the value is `#topRight`, they are stacked in the top right corner of the morph.

Example 1 : Stack layout with two morphs with lower morph extent

![Stack layout with two morphs with lower morph extent](layout_screenshot/StackLayoutExampleWithTwoMorphWithLowerMorphExtent.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: StackLayout new; yourself.
m2 := Morph new color: Color green; extent: 100 @ 100; yourself.
m3 := Morph new color: Color yellow.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 2 : Stack layout with two morphs with upper morph extent

![Stack layout with two morphs with upper morph extent](layout_screenshot/StackLayoutExampleWithTwoMorphWithUpperMorphExtent.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: StackLayout new; yourself.
m2 := Morph new color: Color green.
m3 := Morph new color: Color yellow; extent: 100 @ 100; yourself.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 3 : Stack layout with two morphs with cellPositioning : topRight

![Stack layout with two morphs with cellPositioning topRight](layout_screenshot/StackLayoutExampleWithTwoMorphCellPositioningTopRight.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: StackLayout new; cellPositioning: #topRight; yourself.
m2 := Morph new color: Color green; extent: 100 @ 100; yourself.
m3 := Morph new color: Color yellow.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

Example 4 : Stack layout with two morphs with cellPositioning : bottomRight

![Stack layout with two morphs with cellPositioning bottomRight](layout_screenshot/StackLayoutExampleWithTwoMorphCellPositioningBottomRight.png)
```Smalltalk
| m1 m2 m3 |
m1 := Morph new layoutPolicy: StackLayout new; cellPositioning: #bottomRight; yourself.
m2 := Morph new color: Color green; extent: 100 @ 100; yourself.
m3 := Morph new color: Color yellow.
m1 addMorph: m2.
m1 addMorph: m3.
m1 openInWorld.
```

## Proportionnal layout

This layout resizes the submorphs when the size of their container changes, proportionally to the size of the container.
For doing this, each submorph needs a frame in which it will be displayed.
This frame is given as fractions of the morph, from 0 to 1.
For example, if we give a frame of `(0 @ 0 corner: 0.5 @ 0.5)` to a submorph, it occupies 25% of the morph.
If we resize the container, the submorph is resized proportionally to still occupy 25% of it.

In the following examples, the extent of the window is set after its opening, because a window gets a default size when it opens.

Example 1 : Proportional layout with 25% of the morph area.

![Proportional layout with 25% of the morph area](layout_screenshot/ProportionnalLayoutWithLeftTop50perX50perY.png)
```Smalltalk
| m1 frame sub |
m1 := SystemWindow new.
m1 layoutPolicy: ProportionalLayout new.
frame := (0 @ 0 corner: 0.5 @ 0.5) asLayoutFrame.
sub := Morph new color: Color red.
m1 addMorph: sub fullFrame: frame.
m1 openInWorld.
m1 extent: 300 @ 300.
```

Example 2 : Proportional layout with 50% of the morph area.

![Proportional layout with 50% of the morph area](layout_screenshot/ProportionnalLayoutWithLeftTop50perY.png)
```Smalltalk
| m1 frame sub |
m1 := SystemWindow new.
m1 layoutPolicy: ProportionalLayout new.
frame := (0 @ 0 corner: 1.0 @ 0.5) asLayoutFrame.
sub := Morph new color: Color red.
m1 addMorph: sub fullFrame: frame.
m1 openInWorld.
m1 extent: 300 @ 300.
```

Example 3 : Proportional layout with 100% of the morph area.

![Proportional layout with 100% of the morph area](layout_screenshot/ProportionnalLayoutExampleWithSystemWIndowWithFulllWindow.png)
```Smalltalk
| m1 frame sub |
m1 := SystemWindow new.
m1 layoutPolicy: ProportionalLayout new.
frame := (0 @ 0 corner: 1.0 @ 1.0) asLayoutFrame.
sub := Morph new color: Color red.
m1 addMorph: sub fullFrame: frame.
m1 openInWorld.
m1 extent: 300 @ 300.
```

Example 4 : Proportional layout with 2 morphs, each morph is displayed on 50% of the morph area.

The two morphs share the space because they are in a morph with a table layout, which ignores their frame: `addMorph:fullFrame:` also sets their `hResizing` and `vResizing` to `#spaceFill`.

![Proportional layout with 2 morphs, each morph is displayed on 50% of the morph area](layout_screenshot/ProportionnalLayoutExampleWithSystemWIndowWithTwoMorph.png)
```Smalltalk
| m1 m2 m3 frame sub |
m1 := SystemWindow new.
m1 layoutPolicy: ProportionalLayout new.
frame := (0 @ 0 corner: 1.0 @ 1.0) asLayoutFrame.
sub := Morph new layoutPolicy: TableLayout new.
m3 := Morph new color: Color green; yourself.
m2 := Morph new color: Color red; yourself.
sub addMorph: m2 fullFrame: frame.
sub addMorph: m3 fullFrame: frame.
m1 addMorph: sub fullFrame: frame.
m1 openInWorld.
m1 extent: 300 @ 300.
```

Example 5 : Proportional layout with scrollbar

![Proportional layout with scrollbar](layout_screenshot/ProportionnalLayoutWithScrollBar.png)
```Smalltalk
| window scrollPane pasteUpMorph |
window := Morph new layoutPolicy: ProportionalLayout new.
window extent: 500 @ 500.
scrollPane := ScrollPane new.
pasteUpMorph := Morph new color: Color yellow.
pasteUpMorph extent: 1000 @ 1000.
scrollPane scroller addMorph: pasteUpMorph.
window addMorph: scrollPane fullFrame: (0 @ 0 corner: 1 @ 1).

window openInWorld.
```

## Annexe

No minimal size in particular
