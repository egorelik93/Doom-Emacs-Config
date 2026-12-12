# My Doom Emacs Config

This is my personal Emacs config. I use Doom Emacs these days, so this
is a .doom.d layout rather than the traditional .emacs.d.

![Screenshot](screenshot.png)

## Structure

I use this config on both both Windows and Linux, so [config.el](config.el)
is meant to be cross-platform. Machine-specific settings will be
picked up from config.local.el or local/config.el - those files are ignored by git,
since those settings are not meant to be portable.
My base [init.el](init.el) and [packages.el](packages.el) are included here, but my specific installs
modify them to their needs. Local versions of those exist as well under local/.
A number of flags exist to locally modify enabled doom modules, which can be done in
local/modules.el.

* [config.el](config.el) has been split up into several topic area files,
  prefixed with +.
* [user-lisp](user-lisp) is a second emacs user-lisp directory.
  I have set up doom sync to run `prepare-user-lisp` on it,
  which natively compiles and generates autoloads for these files.
  I use this as a home for semi-independent pieces of elisp - each file
  is like a mini-package, or contains complex modifications to some package.
* [autoload](autoload) is the standard Doom Emacs autoload dir.
  If a file has autoloads but doesn't really need compilation, it goes here instead
  of [user-lisp](user-lisp). Generally this means collections of small functions,
  or infrastructure to support a small set of rarely-called functions.
* [modules](modules) is the standard Doom Emacs home for local modules.
  If I have a config for a particular package or group of packages that naturally
  go together, especially if the config feels not entirely specific to my preferences
  or comparable to what existing modules do, I consider turning it into a module.
* Working local packages can be defined with `local-package!`. This is useful
  for modules to natively compile some utility code.


## Features

Some particular points of interest:

* I am not an evil user, but I have been experimenting with limited modal
  editing lately, and have settled on a modified [boon](https://github.com/jyp/boon). That setup, along with
  older setups I tried, are in [+modal.el](+modal.el) and the `:editor my-modal` module.
* In service to the boon setup, [redirect-evil-to-boon.el](redirect-evil-to-boon.el) hacks doom's `map!`
  macro to conditionally redirect some evil state keybindings to boon.
  This is set up in [init.el](init.el).
* A doom module, `:config default-bindings`, that replaces 
  doom's `:config default +bindings`.
  While I don't use evil, I prefer doom's evil-mode leader key mappings
  to its emacs ones. `default-bindings` generates a mix of the two
  along with some overrides.
* Integration with a QMK keyboard
* I have org mode set up to find all TODOs in org-roam and periodically
  generate an aggregation file, which will get synced to my phone.
* A package install script for MSYS2 that sets up any packages I need from it.
* A workaround for issues of org mode hiding certain characters incorrectly at times.
  The workaround errs on the side of caution; it will show the characters if uncertain,
  settling for just coloring them differently than stock org.
