# Web browser

*WebBrowser* is a project included in Pharo. The goal of the project is to offer to the user the possibility to open a link directly into the default browser of the computer.

It supports Linux (with `xdg-open`), macOS and Windows.

To use it you just need to call:

```Smalltalk
WebBrowser openOn: 'https://pharo.org'
```
