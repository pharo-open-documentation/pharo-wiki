# Getting Pharo running from the command line

Here are some simple steps to get Pharo ready from the command line. 

The following script downloads the image and the stable virtual machine of Pharo 14 in a new folder:

```bash
mkdir pharo14
cd pharo14
curl https://get.pharo.org/64/140+vm | bash
```

For another version, replace `140` with its number: `90` for Pharo 9, `100` for Pharo 10, up to `150` for Pharo 15. `stable+vm` is the current stable version and `alpha+vm` the development one. To download only the image use `https://get.pharo.org/64/140`, and to download only the virtual machine use `https://get.pharo.org/64/vm140`. Check the web page [https://get.pharo.org/64/](https://get.pharo.org/64/) to get all the possible choices. 

This creates the files `Pharo.image` and `Pharo.changes`, the folder `pharo-vm` which contains the virtual machine, and two scripts, `pharo` and `pharo-ui`, which both use it. 

Once installed you can execute Pharo as follows: 

```bash
./pharo-ui Pharo.image 
```

If you do not want Pharo displaying a user interface, you can invoke it as follows: 

```bash
./pharo Pharo.image 
```

## Execute a command

The image understands commands, which are given after its name. For example, to evaluate an expression or to run the tests of a package:

```bash
./pharo Pharo.image eval "1 + 2"
./pharo Pharo.image test "Announcements-Core-Tests"
```

To list the commands:

=== "Pharo 14 and later"

    ```bash
    ./pharo Pharo.image --help
    ```

=== "Pharo 9 to 13"

    ```bash
    ./pharo Pharo.image --list
    ```
