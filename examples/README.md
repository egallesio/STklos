# Some examples in STklos

The files in this directory show some examples in STklos:

- `hello.stk` is a simple hello world. This file can be run directly
  as a script without compiling it by entering `./hello.stk` in a
  terminal.  Running `make` in this directory will also build the file
  `hello`. It is the compiled version of `hello.stk` which can be run
  with `./hello`. As a rule of thumb, any STklos program can be used
  as a script by adding the line

        #!/usr/bin/env stklos

  at the top of the file, and adding the execution bit on the file.
  You can also compile the file with the `stklos-compile` command.
  For instance

        stklos-compile -o hello hello.stk

  compiles the file `hello.stk` and pots the result in file `hello`.

- `secho.stk` is a simple echo program written is STklos. Use the
  `--help` option to see the available options.

- `dice.stk` is a very simple example of scheme program that asks for
   a number `N`, then runs two dice `N` times, and finally prints a
   histogram of the distribution of outcomes.

- `fork-test.stk` is a simple program using the Unix `fork(2)`
  primitive.

- `ascii-draw.stk` is an example of object-oriented program, using
  a large part of the STklos CLOS-like system.

- `threads.stk` is a program with 3 threads. It shows how to use
  threads and mutexes.

- `draw-tree.stk` comes from Nils Holm implementation of the S9 Scheme
  implementation. It permits to draw the structure of a list as an ASCII
  chart.

- `mop-unique-generic.stk` defines a new class `<unique-generic>` which
  defines a generic function which can have only one method associated. This
  permits to define type checked procedures. The `<unique-generic>`s are not
  to efficient and the `<unique-method>s` defined in the file
  `mop-unique-method.stk` are bit faster. 

- `mop-unique-method.stk` defines a new class `<unique-method>` which, when
  added to a generic function, deletes the previous registered methods. This
  permits to define type checked procedures.  The `<unique-method>`s are 
  more efficient than the `<unique-generic>`s defined in the file
  `mop-unique-generic.stk` are bit faster.

- `socket-server.stk` is a simple TCP server. Running it displays the
  port to use for communicating with it. This server accepts only one
  connection and it answers its client by returning the entered lines
  in uppercase.

- `socket-server-fork.stk` is a TCP server which accepts multiple
  clients. When a new connection is detected, a new process is
  launched (using fork) to handle the new connection

- `socket-server-thread.stk` another multiple client TCP server (using
  thread this time).

- `socket-client.stk` is a simple TCP client.

- The directory `C-module` contains a complete example of a simple module
  written in Scheme and in C.
