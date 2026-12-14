Binary installation with OPAM
=======================

[Install OPAM](https://opam.ocaml.org/doc/Install.html), then:

    % opam install herdtools7

Then, to get the newest version:

    % opam update
    % opam upgrade

By default, the ASL feature is not available, to install it:

    % opam install herdtools7-asl-pseudocode herdtools7

Source build
============

Requirements
------------

- OCaml (version >= 4.14.0)
- dune (version >= 3.14.0)
- dune-site (version >= 3.14.0)
- menhir (version >= 20231231)
- zarith
- logs
- Python (version >= 3.9)

We strongly recommend to have this base software installed through the opam
package manager. This means an opam switch needs to be prepared before
installing the dependencies of the project. For example:

    % opam switch create herdtools7 --empty
    % eval $(opam config env --switch=herdtool7 --set-switch)
    % opam install . --deps-only

Notice: Compilation with ocamlbuild is not longer possible

Build
-----

    % make all

Before installation, executables use the resources (libdirs) in the repository.

Testing
-------

The optional dependency `qcheck` can be installed with `opam` as follows:

    % opam install qcheck

Whether or not optional dependencies are installed, the following command
runs the tests, skipping the ones that necessitate non-available dependencies.

    % make test

More information on running more kinds of tests can be found at
[README-tests.md](README-tests.md)

Install
-------

Tools will be installed in PREFIX/bin, and various files in PREFIX/share/herdtools7.
By default (see Makefile) PREFIX is $HOME.
You can change PREFIX by editing the Makefile, or by explicitly defining it
when calling `make`, like so:

    % make PREFIX="$HOME/.local/" install

Relocatable binaries
------------------------

To build portable herdtools7 and ASLRef executables, run:

    opam exec -- dune build --profile=release herdtools7.install asllib/aslref.install
    opam exec -- make install-relocatable PREFIX="$HOME/herdtools-bundle"

Now the directory containing `bin/` and `share/` together can be moved
anywhere in the filesystem. The installed tools find their resources relative
to the executables, so `herd7` and `litmus7` can use the bundled resources
without `-set-libdir`.

Be mindful that the executables still use dynamic libraries so if the
executables are moved across system they might not be able to run.

Static Linux binaries
---------------------

The [Build static binaries workflow](.github/workflows/static-binaries.yml)
builds relocatable, static executables.

Download and extract the artifact into a directory on an x86-64 Linux system.
From that directory, check the executables and their resource paths:

    ./bin/herd7 -libdir
    ./bin/litmus7 -libdir
    ./bin/aslref --version

The first two commands should print paths under the extracted directory.
Running these binaries requires no OCaml installation.
