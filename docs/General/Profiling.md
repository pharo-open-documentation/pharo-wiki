# Profiling
Profiling a program is the act of measuring, for example, the time or space it takes to execute.


## Time Profiling
### Programmatically open a Time Profiler
If `10000 factorial printString` is the program you want to profile, run:
```Smalltalk
TimeProfiler spyOn: [ 10000 factorial printString ]
```
Result: a breakdown of the methods in which the program spent time.

=== "Pharo 14 and later"

    ![Profiler opened on a block in Pharo 14](Profiling_Image_TimeProfilerFromCommandLine.png)

    The profiler UI is composed of multiple parts:

    - The *tree* at the top displays all the nested method calls of the execution with the percentage of time spent in each call. Calls that are too fast to be measured do not appear.
    - The *options* under the tree filter it. *Show only leaves* displays the methods where the time is really spent, which is a good way to find bottlenecks. *Hide nodes under (%)* and *Expand nodes over (%)* let you focus on the expensive calls.
    - The *code* at the bottom displays the source of the selected method.
    - *Full Report* opens a textual report with the tree, the leaf methods (section `**Leaves**`), and the memory and garbage collection statistics.
    - *Show node as root* restricts the tree to the selected call.

=== "Pharo 9 to 13"

    ![Time profiler opened on a block in Pharo 12](Profiling_Image_TimeProfilerFromCommandLine_Pharo12.png)

    The time profiler UI is composed of multiple parts:

    - *Tallies Tree* displays a tree of all the nested method calls of the execution with the percentage of time spent in each call. Calls that are too fast to be measured do not appear.
    - *Code* displays the code of the selected method in the tallies tree.
    - *Statistics* displays memory and garbage collection statistics.
    - *Full report* displays textual information such as the tallies tree and statistics, but also information on leaf methods where most of the time is spent (section `**Leaves**`). This can be a good source of information to find bottlenecks.

> If your block execution time is too short (less than a few milliseconds), the time profiler will not display any result.

The garbage collection statistics are useful when too much execution time is spent in full or incremental garbage collections. This may signal that the code creates too many temporary objects. The code can then be reviewed to create fewer copies or temporary objects. If it is not possible, consider [changing the parameters of the VM](TweakingBigImages.md) to do less garbage collection during the execution of some algorithms.

### Utility methods on blocks to profile
If `1000 factorial` is the program you want to profile, **inspect** or **print**:

```Smalltalk
[ 1000 factorial ] bench
```

Result: the number of times the program was able to run per second. The program runs in a loop for 5 seconds.

=== "Pharo 12 and later"

    `bench` answers a `BenchmarkResult`, which also knows the number of iterations and the elapsed time.

    ![Inspector on the result of bench](Profiling_Image_Bench.png)

=== "Pharo 9 to 11"

    `bench` answers a string such as `'2055.178 per second'`. To get a `BenchmarkResult` instead, use `benchFor:`:

    ```Smalltalk
    [ 1000 factorial ] benchFor: 5 seconds
    ```

You can also check the execution time of a set of instructions by inspecting or printing the result of the `timeToRun` method on blocks like this:

```Smalltalk
[ 1000 factorial ] timeToRun
```

The result is a `Duration`.

### Interactively open a Time Profiler
You can access a UI for the profiler via the *Debug* menu of the menu bar.

=== "Pharo 11 and later"

    Select *Debug > Profiler*.

    ![Profiler entry in the Debug menu](Profiling_Image_TimeProfilerMenuItem.png)

    Type your code in the top box and click *Profile it*. The list next to this button selects the profiler to use.

    ![Profiler tool in Pharo 14](Profiling_Image_TimeProfilerToolUI.png)

    > The filtering options under the tree look a bit different in Pharo 11 to 13, as [this screenshot of Pharo 12](Profiling_Image_TimeProfilerToolUI_Pharo12.png) shows.

=== "Pharo 9 and 10"

    Select *Debug > Time Profiler*.

    ![Time Profiler entry in the Debug menu of Pharo 10](Profiling_Image_TimeProfilerMenuItem_Pharo10.png)

    Type your code in the top box and click *Profile it*.

    ![Time profiler tool in Pharo 10](Profiling_Image_TimeProfilerToolUI_Pharo10.png)

## Space Profiling
Imagine you want to know how many instances of the classes `Point` and `TextMorph` there are in the system, and how much space they occupy. **Inspect**:
```Smalltalk
(SpaceTally new spaceTally: { TextMorph . Point }) items
	asSortedCollection: [ :a :b | a spaceForInstances > b spaceForInstances ]
```
Result:

![Inspector on the space taken by Point and TextMorph](Profiling_Image_SpaceTally.png)
