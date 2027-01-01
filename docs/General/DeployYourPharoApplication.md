# How to deploy a Pharo application

*The purpose of this guide is to help developers deploy a Pharo application. If something is missing, do not hesitate to open an issue.*

**This guide covers Pharo 9 to Pharo 15.**


## Cruiser
Cruiser is a tool to package Pharo applications. The idea is to quickly convert an application in a development environment to a production one.
[https://github.com/VincentBlondeau/Cruiser](https://github.com/VincentBlondeau/Cruiser)


## Clean your image before deployment

In this section we explain various ways to clean an image for deployment. Not all steps are necessary and the benefits are given in each subsection.

### Clean up the system

A first step is to launch a cleanup of the image. Pharo already contains a mechanism to clean up various parts of the system by calling the `#cleanUp` or `#cleanUp:` method of every class implementing it.

It can be done with this snippet:

=== "Pharo 14 and later"

    ```Smalltalk
    Smalltalk cleanUp: true except: {  }
    ```

=== "Pharo 9 to 13"

    ```Smalltalk
    Smalltalk cleanUp: true except: {  } confirming: false
    ```

    The last parameter disables the confirmation dialog of the aggressive cleanup.

The first parameter should be a boolean. If its value is `true` it will launch a more aggressive cleanup and this will destroy resources, etc.
The second parameter allows the developer to exclude some classes from the cleanup by passing an array containing all the classes that should not execute their cleanup.

### Ensure logins are removed from the image

During the deployment of an application it might be a good idea to remove all login information from the image.

In order to do that you can execute this script:

```Smalltalk
| store |

"Remove all repositories from Monticello VCS"
MCRepositoryGroup allSubInstancesDo: [ :group | group repositories do: [ :repository | group removeRepository: repository ] ].

"Remove projects and credentials from Git VCS"
IceRepository registry removeAll.
store := IceCredentialStore current.
store allCredentials do: [ :credentials | store removeCredential: credentials ]
```

The last line also removes the credentials from the file `pharo-local/iceberg/credentials.fuel`, which Iceberg reads again each time it needs them.

With this step done all the credentials should be removed from the image unless you use a project external to Pharo that stores some credentials.

### Close all windows

While deploying an application you might want to ensure every Morph is closed (to remove the Pharo welcome window for example).

This can directly be done via the command:

```Smalltalk
World closeAllWindowsDiscardingChanges
```

### Disable deprecation warning

Pharo contains a deprecation warning system to help the developers to keep their code up to date but in production those warnings should be removed so that the user will not be bothered by them in case a deprecated method is called.

You can do that via:

=== "Pharo 14 and later"

    ```Smalltalk
    Deprecation reaction: IgnoreDeprecationReaction
    ```

=== "Pharo 9 to 13"

    ```Smalltalk
    Deprecation
    	raiseWarning: false;
    	showWarning: false
    ```

### Enable the run without sources and changes files

It is possible to run a Pharo image without `.changes` or `.sources` files.

To do that you can execute:

=== "Pharo 14 and later"

    ```Smalltalk
    NoSourcesManager beCurrent
    ```

    FFI calls work without the sources.

    > Be careful, unloading packages can recompile code, which fails without the sources. Execute this step after [removing the packages](#remove-tests-and-example-packages) that you do not need.

=== "Pharo 9 to 13"

    ```Smalltalk
    NoChangesLog install.
    NoPharoFilesOpener install
    ```

    Note that FFI needs the sources to work properly. If your application uses FFI calls you will need to install a compiler plugin which removes this need:

    ```Smalltalk
    FFICompilerPlugin install
    ```

### Disable creation of STDio files on Windows

On Windows there are two ways to launch a Pharo image. The first uses the `Pharo.exe` executable and the second `PharoConsole.exe`. The difference between them is that the former will be launched without a terminal and will create files to write STDio outputs. The second will open a terminal with Pharo to manage STDio.

It is possible to disable the writing of the STDio files on Windows with this code:

```Smalltalk
Stdio useNullStreams
```

### Remove tests and example packages

In production, example and test packages are useless. You can find below a script to unload them. 

> Be careful, this script is based on a heuristic. If the naming conventions or dependencies are not well managed this might break your application. Please test your application after using such a script.

=== "Pharo 12 and later"

    ```Smalltalk
    | substrings |
    substrings := #( 'Test' 'Example' 'Mock' 'Demo' ).

    PackageOrganizer default packages
    	select: [ :package | substrings anySatisfy: [ :substring | package name includesSubstring: substring ] ]
    	thenDo: [ :package | package removeFromSystem ]
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    | substrings |
    substrings := #( 'Test' 'Example' 'Mock' 'Demo' ).

    RPackageOrganizer default packages
    	select: [ :package | substrings anySatisfy: [ :substring | package name includesSubstring: substring ] ]
    	thenDo: [ :package | package removeFromSystem ]
    ```

### Disable Monticello cache

By default, Monticello uses a cache. It is possible to disable this cache with this script:

```Smalltalk
MCCacheRepository uniqueInstance disable
```

### Disable Epicea

Pharo contains a record system to recover changes: *Epicea*. This system logs a lot of events on disk.

It is possible to disable Epicea like this:

```Smalltalk
EpMonitor reset
```

### Garbage collect

As last step of the deployment I would recommend launching a full garbage collection of the system to clean all dead instances from the image:

```Smalltalk
5 timesRepeat: [ Smalltalk garbageCollect ]
```

### Delete pharo-local folder

Pharo works with a local folder containing caches. This folder is called `pharo-local` and is next to the image. It is recommended to delete this folder, or to not include this folder in the distribution.

## Sources obfuscation

When deploying a commercial application on the customer's infrastructure, we might want to protect our code. This section will give some advice on how to protect the source code of your application.

> WARNING: What will be described here is not a perfect solution. We are aware it will still have some weaknesses, but at least it will make it much harder to get the source code of the application.

This section works with the previous section as well. We recommend to:

* Run without the sources file
* Run without the changes file
* Disable Epicea
* Remove the logins of your image

### Force omission of startup preferences

At launch Pharo tries to load preferences. Since the user can execute Smalltalk code via those preferences, we recommend to disable the preference mechanism with this code:

=== "Pharo 14 and later"

    ```Smalltalk
    PharoOptionsHandler shouldIgnorePreferences: true
    ```

=== "Pharo 9 to 13"

    ```Smalltalk
    PharoCommandLineHandler forcePreferencesOmission: true
    ```

### Protect command lines by a password

=== "Pharo 14 and later"

    The command line was rewritten in Pharo 14 and it does not support passwords anymore.

    > WARNING: The class `CommandLinePasswordManager` still exists and accepts a password, but the command line never asks for it. Do not rely on it: anybody who has the image can execute code with `./pharo MyApplication.image eval`.

=== "Pharo 9 to 13"

    Since the user can interact with Pharo via the command line, we recommend to protect command lines with a password.

    The password is not saved in clear. It is hashed using pepper and iterations.

    If you wish to define *application* command lines that do not need a password protection, implement the method `requireDeploymentPassword` on the class side of your command lines to return `false`.

    ```Smalltalk
    "Enable password protection"
    CommandLinePasswordManager protectCommandLinesByPasswordWith: 'PharoPassword'.

    "You can also customize the pepper and number of iterations for the hashing of the password."
    CommandLinePasswordManager protectCommandLinesByPasswordWith: 'PharoPassword' pepper: 'SomePepper' numberOfHashIterations: 10.

    "Remove password protection"
    CommandLinePasswordManager removePasswordProtection
    ```

### Remove the decompiler

Without the sources and changes files the user does not have the source code shipped with the application, but they still have the byte code of the application. To make it harder to exploit if they succeed in getting a part of the byte code, you can unload the decompiler from the image with the piece of code:

=== "Pharo 12 and later"

    ```Smalltalk
    PackageOrganizer default packages
    	select: [ :package | package name includesSubstring: 'Flashback' ]
    	thenDo: [ :package | package removeFromSystem ]
    ```

=== "Pharo 9 to 11"

    ```Smalltalk
    RPackageOrganizer default packages
    	select: [ :package | package name includesSubstring: 'Flashback' ]
    	thenDo: [ :package | package removeFromSystem ]
    ```

### Disable global shortcuts

If the customer has access to the Pharo image it is recommended to disable global shortcuts that can help to open tools.

It is doable this way:

```Smalltalk
KMRepository default globalCategories do: [ :category |
	category allEntries keymaps do: [ :keymap | keymap shortcut: KMNoShortcut new ] ]
```

### Disable WorldMenu, Menubar and Taskbar

To block the access to the tools it is possible to disable the world menu, the taskbar and the menu bar from Pharo with this piece of code:

```Smalltalk
"Disable world menu and menubar"
WorldState desktopMenuPragmaKeyword: ''.

"Disable Menubar only"
MenubarMorph showMenubar: false.

"Disable WorldMenu only"
PasteUpMorph shouldShowWorldMenu: false.

"Disable taskbar"
TaskbarMorph showTaskbar: false.
```

### Disable progress bar interrupt button

If you show progress in your application via a progress bar, the user can click on the red cross to stop the action and open a debugger.

It is possible to remove this possibility by executing:

```Smalltalk
JobProgressBarMorph isInterruptible: false
```

> In Pharo 9 this message is called `isInterruptable:`.

### Disable process interruption button

In Pharo, it is possible to interrupt the current process via the `cmd + .` shortcut. This feature can be disabled:

```Smalltalk
UserInterruptHandler cmdDotEnabled: false
```

### Disable drag and drop in Pharo

It is possible to drop files in Pharo to install code in it. It is recommended to disable this feature to prevent users from injecting code into the application:

```Smalltalk
WorldMorph allowDropFiles: false
```

### Disable Morph's Halos

To remove the option to open Halos around the Morphs of Pharo you can execute:

```Smalltalk
Morph halosEnabled: false
```

### Disable Debugger

When deploying a private application you do not want the user to get a bug and access the code through the debugger.

When an error is not handled, Pharo opens the available debugger with the highest rank. The default debugger has the rank 10. To replace it, create a class using the trait `TDebugger` with a higher rank.

#### Create your own debugger

Define the class of the debugger:

=== "Pharo 10 and later"

    ```Smalltalk
    Object << #MyDebugger
    	traits: { TDebugger };
    	package: 'MyApplication'
    ```

=== "Pharo 9"

    ```Smalltalk
    Object subclass: #MyDebugger
    	uses: TDebugger
    	instanceVariableNames: ''
    	classVariableNames: ''
    	package: 'MyApplication'
    ```

Then implement the class side method `#debugSession:`, which is called with the error to debug.

For a debugger that does nothing:

```Smalltalk
MyDebugger class >> debugSession: aDebugSession
	"Do nothing"
```

For a debugger exporting the error in a file:

```Smalltalk
MyDebugger class >> debugSession: aDebugSession

	'errors.log' asFileReference
		ensureCreateFile;
		writeStreamDo: [ :stream |
			stream
				setToEnd;
				<< 'ERROR. Here is the stack:';
				<< OSPlatform current lineEnding.
			aDebugSession interruptedContext printStackTraceOn: stream ]
```

> In Pharo 9 to 13, use `shortDebugStackOn:` instead of `printStackTraceOn:`.

You then need to give it the highest rank:

```Smalltalk
MyDebugger rank: 11
```

### Open a morph in full screen

When the application contains a user interface embedded in Pharo, we can open it in full screen to ensure the user cannot access the content behind it.

To do that we can create a Spec presenter and open it in place of the whole Pharo desktop, including the menu bar and the taskbar, with this command:

```Smalltalk
MyPresenter new asWorldWindow open
```

Remember to add a way to quit the application, such as a `quit` button.

If the application does not need any user interface, run the image with the `--headless` option of the virtual machine instead.

## Change the logo and window title of the application

It is possible to change the title and the logo of the window of the Pharo application.

To do that you can execute:

=== "Pharo 10 and later"

    ```Smalltalk
    | renderer |
    renderer := self currentWorld worldState worldRenderer.
    renderer windowTitle: 'MyApplication'.
    renderer icon: (ImageReadWriter formFromFileNamed: (FileLocator imageDirectory / 'testLogo.png') fullName)
    ```

    Pharo sets its own title and logo each time it opens its window, so this code needs to be executed at each startup of the image. See [Session management documentation](SessionsManagement.md).

=== "Pharo 9"

    This works on Windows only.

    ```Smalltalk
    DisplayScreen setWindowTitle: 'MyApplication'.

    DisplayScreen hostWindowIcon: (FileLocator imageDirectory / 'testLogo.ico') asFileReference fullName
    ```

## Deploy a Seaside application

This section will cover a specific kind of deployment: the deployment of a web application with Seaside.

### Prepare the image

It is recommended to prepare the image for deployment. This section will cover some possible configurations you can apply to your image.

> Note: This section only contains suggestions and it might be missing interesting options. If you have an idea of a missing section, do not hesitate to open an issue.

#### Set server mode

When deploying an application as a server, it is possible to change a setting to slow down the rendering cycle of the image and increase performance. It can be done like this:

```Smalltalk
WorldState serverMode: true
```

#### Unregister applications

When building your Seaside image it is possible that some Seaside applications got registered (demos for example).

It is possible to unregister them like this:

```Smalltalk
| applicationsToUnregister |
applicationsToUnregister := WAAdmin defaultDispatcher handlers keys \ #('myApplication' 'files' 'myHandler' 'config').
applicationsToUnregister do: [ :appName | WAAdmin defaultDispatcher unregister: (WAAdmin defaultDispatcher handlerAt: appName) ]
```

#### Set default application

Applications must have a name in Seaside and the name should be in the URL. However, it is possible to define a default application which will be selected in case no application name is in the URL. 

```Smalltalk
WAAdmin defaultDispatcher defaultName: 'myApplicationName'
```

#### Disable development toolbar

In case you load a version of Seaside containing development tools, your application will come with a development toolbar. 

It is possible to remove it by executing:

```Smalltalk
WAAdmin applicationDefaults removeParent: WADevelopmentConfiguration instance
```

Then you need to initialize your application.

#### Protect configuration by a password

In case you keep the configuration application available to the user, you might want to protect it by a password. It can be done like this:

```Smalltalk
| application |
application := WAAdmin defaultDispatcher handlerAt: 'config'.
application configuration addParent: WAAuthConfiguration instance.
application
	preferenceAt: #login put: 'admin';
	preferenceAt: #passwordHash put: (GRPlatform current secureHashFor: 'seasideiscool').
application addFilter: WAAuthenticationFilter new
```

### Deploy with a Ngnix server

This section will cover the configuration needed to deploy an image with a nginx server.

#### Launch the image

In general I (the author of this documentation) use a continuous integration server to generate my image and then I have a script to deploy the image. In this example the archive comes from Jenkins, but it can also come from a GitHub release. See [how to save release artifacts with GitHub Actions](GithubActions.md#save-releases-artifacts).

My script looks like this:

```bash
#!/usr/bin/env bash
set -vx

# Where to deploy the application
export DEST=/srv/app/mdl
# Pharo version for the deployment
export PHARO=140
# Location of the zip containing the archive
export ARCHIVE_LOCATION=/var/lib/jenkins/workspace/MaterialDesignLite/PHARO/$PHARO/VERSION/master/

# To launch an image I use a screen, else the image will close with my ssh session. Here I ensure the session used is closed.
screen -S mdl -X quit

# Remove the old version
rm -rf $DEST/{MaterialDesignLite.*,pharo*,*.sources,Pharo*}

# Copy the application
cp ${ARCHIVE_LOCATION}MaterialDesignLite.zip $DEST/
cd $DEST

# Get a VM and unzip the application
wget --quiet -O - https://get.pharo.org/64/vm${PHARO} | bash
unzip MaterialDesignLite.zip

# Launch the application and initialize it on a free and open port
./pharo MaterialDesignLite.image eval --save "
MDLDemo initializeAs: 'mdl'.

WAAdmin defaultDispatcher defaultName: 'mdl'.

ZnZincServerAdaptor startOn: 8088"

#Launch the image in a screen
screen -Sdm mdl ./pharo MaterialDesignLite.image eval --keepAlive true
```

> The `--keepAlive` option exists since Pharo 14. In Pharo 9 to 13, the last line is `screen -Sdm mdl ./pharo MaterialDesignLite.image --no-quit`.

#### HTTP deployment

Now that the image is launched we need to dispatch it via nginx.

In order to do that over HTTP I use this configuration:

```nginx
server {
  listen 80; #Since it's a web application, listen port 80
  listen [::]:80; #Same for IPv6
  server_name {Domain name. Example mysite.com}; #Set your domain name
  server_tokens off;  #Do not display nginx version for security reasons

  access_log /var/log/nginx/{log name}.log; #logging
  error_log /var/log/nginx/{error log name}.log; #error logging

  root {Path to the root. For example /srv/myApp/};

  location = / {
    try_files $uri $uri/index.html @proxy;
  }

  #use a proxy for your seaside application
  location @proxy {
    rewrite ^ /{Seaside application name. For example TelescopeDemo}$1 last;
  }

  location /{Seaside application name. For example TelescopeDemo} {
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_pass http://127.0.0.1:{Port on which your ZincServerAdaptor listen. For example 8080};
  }

  # This is for the file libraries
  location /files {
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_pass http://127.0.0.1:{Port on which your ZincServerAdaptor listen. For example 8080};
  }

}
```

#### HTTPS deployment

The previous option works but is not secured. It is recommended to generate a TLS certificate (with `let's encrypt` via `certbot` for example) and to deploy over HTTPS.

Then the configuration will look like this:

```nginx
server {
  listen 80; #Since it's a web application, listen port 80
  listen [::]:80; #Same for IPv6
  server_name {Domain name. Example mysite.com}; #Set your domain name
  server_tokens off;  #Do not display nginx version for security reasons
  return 301 https://$server_name$request_uri; #Redirect HTTP -> HTTPS
}

server {
  listen 443 ssl http2; #Listen to port 443 for HTTPS
  listen [::]:443 ssl http2; #Same for IPv6
  server_name {Domain name. Example mysite.com}; #Set your domain name
  server_tokens off;  #Do not display nginx version for security reasons
  ssl_certificate {path to your public certificate key}.pem;
  ssl_certificate_key {path to your private certificate key}.pem;

  access_log /var/log/nginx/{log name}.log; #logging
  error_log /var/log/nginx/{error log name}.log; #error logging

  root {Path to the root. For example /srv/myApp/};

  location = / {
    try_files $uri $uri/index.html @proxy;
  }

  #use a proxy for your seaside application
  location @proxy {
    rewrite ^ /{Seaside application name. For example TelescopeDemo}$1 last;
  }

  location /{Seaside application name. For example TelescopeDemo} {
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_pass http://127.0.0.1:{Port on which your ZincServerAdaptor listen. For example 8080};
  }

  # This is for the file libraries
  location /files {
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_pass http://127.0.0.1:{Port on which your ZincServerAdaptor listen. For example 8080};
  }
}
```

