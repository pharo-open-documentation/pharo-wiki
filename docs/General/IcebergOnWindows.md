# Iceberg on Windows Workaround


Long file names in Windows raise the error message  “Failed to stat file ‘filename’: The filename or extension is too long”.

The Windows problem with long filenames is a constraint of [libgit](https://libgit2.org/libgit2/#HEAD) library that is used in Pharo (Iceberg accesses git through this exact library). It mostly occurs with repositories in the FileTree format, which tends to have long paths. This was one of the main drivers in creating the Tonel format. There are two possible ways to fix it:

1. Make path to Pharo Image short.
2. Convert the repository to the Tonel format: in Iceberg there is a menu item in the *Extra* menu.

Here’s more about them:

## Make path to the Pharo Image shorter

If you are simply using a standalone Pharo [download](https://pharo.org/download), you can just move your image and VM a few folders up. However, if you are using [Pharo Launcher](https://pharo.org/download), you have to access the settings, to change where it stores images it will create in the future, as well as move all the existing images and VMs up. Here’s how to do it.

In Pharo Launcher, in the bottom right corner you can see a button ‘open settings’ — click on it.

![Button to open the settings of Pharo Launcher](win_2.png)

In the settings, if you expand the ‘Pharo Launcher’ tab you can see the following options:

![Settings of Pharo Launcher](win_3.png)

In the first, third and fourth options, change directories without disrupting the dependencies (images in ‘images’, template sources one folder up, etc). When you change the paths, the upper right corner of each of the text boxes will be yellow, which means unsaved changes (that is also the logic inside Pharo). You have to position your cursor in each of the text boxes and press (ctrl+s) to save the changes.

Don’t forget that this section only means images and VMs it will create in the future, so you should also manually move your already existing images and VMs to the same folder you listed. 

Now, everything should work!

## Convert the repository to the Tonel format

Note re FileTree/Tonel: A FileTree represents a hierarchy of files. [Tonel](https://github.com/pharo-vcs/tonel) is a file-per-class format — class and all methods are stored in a single file, which is better than having a file for each method because the code is easier to read outside of Pharo and it creates less files on the hard drive. Tonel also prevents some trouble with git on Windows due to number of files and subdirectory depth that create path exceeding windows limit.

Iceberg can convert a repository. Open Iceberg (*Browse > Git Repositories Browser*, or *Browse > Iceberg* in Pharo 9 and 10), right-click on the repository, and select *Extra > Convert repository sources to tonel*. It will migrate the code for you, in a new branch.

![Extra menu of a repository in Iceberg](win_4.png)

> Note: this option is only possible if the repository is not already in the Tonel format. If it is, the only option is to shorten the path.
