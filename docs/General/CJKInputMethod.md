# Using CJK (Chinese, Japanese, and Korean) Input Method

It's possible to use CJK input method in Pharo. Tested under Pharo 8 on macOS, Linux and Windows.

To display the characters, you also need [a font which covers them](CJKCharacter.md).

## Linux

Pharo opens its window with SDL2, and SDL2 finds the input method through environment variables. With Fcitx5, set those ones before launching Pharo (see the [Fcitx documentation](https://fcitx-im.org/wiki/Setup_Fcitx_5)):

```bash
export XMODIFIERS=@im=fcitx
export SDL_IM_MODULE=fcitx
```

> Note: The option `-compositioninput` of the virtual machine, needed until Pharo 8, does not exist anymore in the virtual machines of Pharo 9 and later.
