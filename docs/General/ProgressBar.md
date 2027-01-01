# Progress bar

This document covers different ways to display a progress bar during code execution.

## Progress bar on iterators

The easiest way to create a progress bar is to use the method `do:displayingProgress:`. This method is available on Collections and adds a progress bar automatically updated during iterations.

```Smalltalk
(1 to: 100) do: [ :each | 100 milliSeconds wait ] displayingProgress: [ :each | 'Iterating step ' , each asString ]
```

Refresh time can also be customized if better performances are needed. For example, the following code will update the progress bar every 2 seconds:

```Smalltalk
(1 to: 100) do: [ :each | 100 milliSeconds wait ] displayingProgress: [ :each | 'Iterating step ' , each asString ] every: 2000
```

## Use Jobs

Another way to display a progress bar is to use Jobs. The progress is a number between 0 and 1.

=== "Pharo 14 and later"

    ```Smalltalk
    [ :job |
    	job title: 'Let us get started'.
    	1 to: 10 do: [ :each |
    		job progress: 0.1 * each title: 'Youpi ' , each printString.
    		100 milliSeconds wait ] ] asJob run
    ```

    The progress bar ignores an update that comes less than 60 milliseconds after the previous one. This is why `progress:title:` is better than `progress:` followed by `title:`: it updates both at the same time.

=== "Pharo 9 to 13"

    ```Smalltalk
    [ :job |
    	job title: 'Let us get started'.
    	1 to: 10 do: [ :each |
    		job
    			progress: 0.1 * each;
    			title: 'Youpi ' , each printString.
    		100 milliSeconds wait ] ] asJob run
    ```

A job can also count between a minimum and a maximum:

```Smalltalk
[ :job |
	1 to: 10 do: [ :each |
		job currentValue: each.
		100 milliSeconds wait ] ] asJob
	title: 'Let us get started';
	min: 1;
	max: 10;
	run
```

> In older code you may see `UIManager default displayProgress:from:to:during:`. It creates a job in the same way, and it is deprecated since Pharo 14.

Be careful while using jobs. They might cause performance issues when time between two steps is short.

However, the following code shows a way to avoid these issues.

```Smalltalk
[ :job |
	| lastUpdate |
	lastUpdate := 0.
	1 to: 40 do: [ :each |
		(Time millisecondsSince: lastUpdate) >= 500 ifTrue: [
			job currentValue: each.
			lastUpdate := Time millisecondClockValue ].
		100 milliSeconds wait ] ] asJob
	title: 'Let us get started';
	min: 1;
	max: 40;
	run
```

The trick is to leave at least 500 milliseconds between two updates instead of updating the bar each time we go through the loop.
