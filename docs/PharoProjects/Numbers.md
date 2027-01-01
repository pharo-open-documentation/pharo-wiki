# Numbers
This page provides some hints for using Pharo's numbers. For more detailed information, check [Pharo by Example book](http://books.pharo.org/pharo-by-example).


## Numbers are not primitive
As written in [Pharo by Example book](http://books.pharo.org/pharo-by-example),

> Remarkably, numbers in Smalltalk are not primitive data values but true objects. Of course numbers are implemented efficiently in the virtual machine, but the Number hierarchy is as perfectly accessible and extensible as any other portion of the Smalltalk class hierarchy. - [Pharo by Example](http://books.pharo.org/pharo-by-example), Chapter 8 Section 2

Which is an interesting feature because it means that extension methods can be added to create objects holding a quantity. This is what is done for `Duration`s:

```Smalltalk
5 seconds. "0:00:00:05"
```

The `#seconds` method creates a new instance of `Duration` representing this number of seconds.

## Scaled decimals
Scaled decimals (`ScaledDecimal`) model exact numbers printed with a fixed number of decimals. They are handy when dealing with money for example. It is possible to create a `ScaledDecimal` from its literal form using the `s` notation: `1.45s2` stores 1.45 and prints it with 2 decimals.

The value is kept as a fraction, so that the operations do not lose precision. Multiplying two scaled decimals adds their scales:

```Smalltalk
0.1s2 * 3 = 0.3s2. "true"
1.45s2 * 1.45s2. "2.1025s4"
(1/3) asScaledDecimal: 2. "0.33s2"
```

## Special numbers
- Infinity: `Float infinity`
- Negative infinity: `Float negativeInfinity`
- Not a number: `Float nan`
- Pi, 2\*Pi, 3\*Pi: `Float pi. Float twoPi. Float threePi`
- Euler's number: `Float e`

## Parse number
The class-side methods `#readFrom:` and `#readFrom:base:` of `Number` class allow one to parse a number from a `String`. Here are some examples:

```Smalltalk
Number readFrom: '10'. "10"
Number readFrom: '10' base: 2. "2"
Number readFrom: '1.0'. "1.0"
```

A specific subclass of `Number` can be used to ensure that the object created by the parser is of a specific kind:

```Smalltalk
Integer readFrom: '10'. "10"
Float readFrom: '1'. "1.0"
```

If the string does not start with a number, those methods raise an error.
