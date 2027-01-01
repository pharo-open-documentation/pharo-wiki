# How to get Pharo running on WSL

Pharo can be run under the Windows Subsystem for Linux (WSL), on Windows 10 and Windows 11.

- Install WSL (see [microsoft documentation](https://learn.microsoft.com/en-us/windows/wsl/install)). Use WSL 2, which can [run Linux GUI applications](https://learn.microsoft.com/en-us/windows/wsl/tutorials/gui-apps). 
- If your version of Windows or WSL does not support GUI applications, install an X Server for Windows (I used [VcXsrv](https://sourceforge.net/projects/vcxsrv/)).
- If libraries are missing for the display used by Pharo, install [Mesa](https://wiki.debian.org/Mesa) with `sudo apt install mesa-utils`.
- Install Pharo:

```bash
mkdir MyPharo
cd MyPharo/
curl -L https://get.pharo.org/64/stable+vm | bash
./pharo-ui Pharo.image
```

The last step can also be the Pharo Launcher. To get another version of Pharo, see [how to run Pharo from the command line](HowToRunPharoFromCommandLine.md).

> Note: Use the 64 bits version of Pharo. Pharo 32 bits is not compatible because of a missing part of the kernel.

For other Pharo/WSL issues, see [this blog](https://fuhrmanator.github.io/2019/02/27/Pharo-in-WSL.html). 
