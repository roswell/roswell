# Roswell - Common Lisp environment setup Utility.

[![Build Status](https://travis-ci.org/roswell/roswell.svg?branch=master)](https://travis-ci.org/roswell/roswell)
[![Quicklisp](http://quickdocs.org/badge/roswell.svg)](http://quickdocs.org/roswell/)

Roswell is a Lisp implementation installer/manager, launcher, and much more!

Roswell started out as a command-line tool with the aim to make installing and managing Common Lisp implementations really simple and easy.

Roswell has now evolved into a full-stack environment for Common Lisp development, and has many features that makes it easy to test, share, and distribute your Lisp applications.
With Roswell, we aim to push the Common Lisp community to a whole new level of productivity.

Roswell is still in beta. Despite this, the basic interfaces are stable and not likely to change. Roswell currently works well on Unix-like platforms such as Linux, macOS and FreeBSD.
Roswell also works on other operating systems, but currently some parts or features might be missing or unstable.

Checkout [issues list](https://github.com/roswell/roswell/issues) if you are interested in what's lacking.

## Installation, Dependency & Usage

See our [github wiki](https://github.com/roswell/roswell/wiki).
We provide prebuilt binaries for homebrew on macOS, various Linux distributions and **also on Windows**.
* [Linux](https://github.com/roswell/roswell/wiki/Installation#linux)
* [FreeBSD](https://github.com/roswell/roswell/wiki/Installation#freebsd)
* [macOS (via Homebrew)](https://github.com/roswell/roswell/wiki/Installation#mac-os-x--homebrew)
* [Windows](https://github.com/roswell/roswell/wiki/Installation#windows)
* [Building from Source](https://github.com/roswell/roswell/wiki/Installation#building-from-source)

## Features

[Feature comparison is available!](https://github.com/roswell/roswell/wiki/How-is-Roswell-different)

* Implementation Manager
* Scripting environment (similar to cl-launch)
* Building utility (similar to buildapp)
* **Novel** : Easier setup for initializing a script
* **Novel** : Better integration to the command-line interface (Bash completion, etc)
* **Novel** : Infrastructure for bundling/installing the scripts to/from a quicklisp system
* **Novel** : Better support for Windows environment (tested exhaustively)
* **Novel** : Better integration to CI environment (e.g. [Travis-CI](https://github.com/roswell/roswell/wiki/Travis-CI), [CircleCI](https://github.com/roswell/roswell/wiki/Circle-CI), [Coveralls](https://github.com/roswell/roswell/wiki/Coveralls))

## Usage

Roswell has git-like subcommands which resemble that of cl-launch, buildapp.

```
$ ros
Common Lisp environment setup Utility.

Usage:

   ros [options] Command [arguments...]
or
   ros [options] [[--] script-path arguments...]

commands:
   run       Run repl
   install   Install a given implementation or a system for roswell environment
   update    Update installed systems.
   build     Make executable from script.
   use       Change default implementation.
   init      Creates a new ros script, optionally based on a template.
   list      List Information
   delete    Delete installed implementations
   config    Get and set options
   version   Show the roswell version information

Use "ros help [command]" for more information about a command.

Additional help topics:

   options

Use "ros help [topic]" for more information about the topic.
```

### Managing/Installing Several Lisp Installations

    $ ros list versions         # displays a list of all installable implementations
    
    $ ros install sbcl-bin      # default sbcl
    $ ros install sbcl          # The newest released version of sbcl
    $ ros install ccl-bin       # default prebuilt binary of ccl
    $ ros install sbcl/1.2.0    # A specific version of sbcl
    
    $ ros list installed sbcl   # Listing the installed implementations
    $ ros run -- --version      # check which implementation is used
    SBCL 1.2.15
    $ ros use sbcl/1.2.3        # change the default implementation

To use an implementation that was not installed by roswell, use i.e. `ros use sbcl/system`.

To install a prebuilt [Miser](https://github.com/coalton-lang/miser) release:

```sh
ros install miser
ros list versions miser
ros install miser/0.0.1
ros -L miser run -- --version
ros -L miser -e '(format t "~A~%" (asdf:asdf-version))' -q
```

Miser binaries are available for macOS ARM64 and for Linux and Windows on
x86-64 and ARM64. Roswell uses the static release on Linux and the ASDF module
shipped with Miser. Quicklisp loading is opt-in with `-Q` on Miser. Set
`QUICKLISP_HOME` to a directory ending in a slash to select a Quicklisp
installation. The standard client can load an existing setup, but some
operations, such as downloading a distribution, require a networking backend
that supports Miser.

Build a standalone executable from a Roswell script with
`ros -L miser build ./foo.ros`, then run `./foo` (`foo.exe` on Windows).
To save a reusable Miser world and resume it by name:

```sh
ros -L miser -e '(defparameter *answer* 42)' dump output demo
ros -L miser -m demo -e '(print *answer*)' -q
```

Use `miser.level` to control how much Miser removes when saving a program
or world. The default is `0`. These examples build a smaller executable
and save a world without docstrings.

```sh
ros -L miser build ./foo.ros miser.level=3
ros -L miser miser.level=3 dump executable ./foo.ros -o ./small-foo
ros -L miser miser.level=1 dump output compact
```

| Level | What Miser removes from an executable |
| --- | --- |
| 0 | Unreachable objects only |
| 1 | Also removes docstrings |
| 2 | Also removes the compiler (including `eval`), interactive debugger, debug information and `MISER-EXE` |
| 3 | Also removes unused symbols, packages, classes and methods |
| 4 | Same as level 3 in Miser 0.0.1 |

Override the level's defaults independently with `miser.keep-compiler` and
`miser.keep-debugger`. Each accepts `t` to keep the component or `nil` to
remove it. You can also use `true`/`false` or `1`/`0`.

```sh
# Remove only the compiler. The program can still enter the debugger.
ros -L miser build ./foo.ros miser.keep-compiler=nil
# Keep eval and runtime compilation, remove the interactive debugger.
ros -L miser build ./foo.ros miser.keep-debugger=nil
# Retain the compiler even at level 3.
ros -L miser miser.level=3 miser.keep-compiler=t dump executable ./foo.ros -o ./small-foo
```

Keeping the debugger makes it available to the program. The program can
enable it with `(miser-ext:enable-debugger)`. Without the interactive debugger,
Miser reports unhandled errors with a backtrace and exits.

At levels 3 and 4, test code that looks up functions by name. Roswell keeps
the entry point and startup commands, but Miser may remove other dynamically
referenced functions.

For `dump output`, Roswell keeps the compiler by default at every level
because `ros -m` uses `eval` at startup. The debugger follows the level
unless overridden. Roswell also keeps `MISER-EXE`, packages and methods.
If you explicitly remove the compiler, pass the world and a compiled tape
to the same version of Miser using `run --`:

```sh
ros -L miser -e '(compile-file "app.lisp" :output-file "app.tape")' -q
ros -L miser miser.keep-compiler=nil dump output -o app.mir
ros -L miser run -- app.mir app.tape
```

#### Cross-compiling Miser executables

Set `miser.platform` to build for another system. For example, on an ARM64
Mac you can build a static Linux x86-64 executable with either command:

```sh
ros -L miser build ./foo.ros miser.platform=linux-x86_64-musl miser.level=3
ros -L miser miser.platform=linux-x86_64-musl miser.level=3 dump executable ./foo.ros -o ./foo-linux
```

The first command writes `./foo` and can replace a previous native build.
Use the second form to give each target a distinct filename.

| Target | Values for `miser.platform` |
| --- | --- |
| Linux (glibc) | `linux-x86_64`, `linux-arm64` |
| Linux (static) | `linux-x86_64-musl`, `linux-arm64-musl` |
| macOS | `macos-arm64` |
| Windows | `windows-x86_64`, `windows-arm64` |

Roswell downloads the target release matching the running Miser version
and caches the ZIP and extracted VM under `archives/` in the Roswell home.
Miser bundles that VM with the Lisp bytecode. The script loads on the build
machine, so reader conditionals such as `#+linux` use the host's features.
Check platform-specific code and foreign libraries on the target system.

The list of supported implementations continues to grow!

By default roswell downloads the default stable lisp implementation (sbcl-bin). To use system implementation from the start run `ros lisp=sbcl-bin/system setup` before anything else.

### Installing scripts

It is also possible to install scripts using `ros install`:

    $ ros install qlot            # will install a program from quicklisp
    $ ros install fukamachi/qlot  # will install it from the GitHub

To add installable scripts into the system, you need to put roswell
scripts (files having `.ros` extensions) into a `roswell` subdirectory.
Take a look at [qlot's roswell/qlot.ros](https://github.com/fukamachi/qlot/tree/master/roswell).


### Scripting with Roswell

```diff
$ ros init
Usage: ros init [template] name [options...]

$ ros init fact
Successfully generated: fact.ros

$ emacs fact.ros
## editing the fact.ros ...

$ cat fact.ros
#!/bin/sh
#|-*- mode:lisp -*-|#
#|
exec ros -Q -- $0 "$@"
|#

(defun fact (n)
  (if (zerop n)
      1
      (* n (fact (1- n)))))

(defun main (n &rest argv)
  (declare (ignore argv))
  (format t "~&Factorial ~D = ~D~%" n (fact (parse-integer n))))

$ ./fact.ros 10
Factorial 10 = 3628800
```

## Chef recipe for roswell

[@Rudolph-Miller](https://github.com/Rudolph-Miller) is providing a Chef recipe for setting roswell up.

- [Rudolph-Miller/chef-roswell](https://github.com/Rudolph-Miller/chef-roswell)

## Roswell with CircleCI

[@fukamachi](https://github.com/fukamachi) use Roswell with CircleCI.

- [fukamachi/legion/circle.yml](https://github.com/fukamachi/legion/blob/master/circle.yml)

## Naming Origin 'roswell'
From &lsquo;[made with secret alien technology](http://www.lisperati.com/logo.html)&rsquo;.

I felt making it easier to use Lisp for people is a kind of making opportunity for humanbeings to mingle with alien technology. I recall &lsquo;roswell incident&rsquo; by the concept. I'm not sure what you feel.

## See Also
+ [cl-launch](http://cliki.net/cl-launch) : influenced by the project of command line parameters design.

## Author
SANO Masatoshi (snmsts@gmail.com)

## Contributors
 * Eitaro Fukamachi (e.arrows@gmail.com)
 * Tomoya KAWANISHI (chopsticks.tk.ppfm@gmail.com)
 * Masataro Asai (guicho2.71828@gmail.com)

## Special Thanks to
 * Eitaro Fukamachi (e.arrows@gmail.com) for naming this project.
 * Sunrin SHIMURA for [sionescu/cim](https://github.com/sionescu/CIM) that motivate me to start this project.

## Project
 * https://github.com/roswell/roswell

## License
Licensed under the MIT License.
