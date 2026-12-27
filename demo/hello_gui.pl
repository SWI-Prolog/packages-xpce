/*  Hello world as a stand-alone graphical application.

    This file is in the public domain.

    Run from source using

        swipl hello_gui.pl [Name]

    To create a stand-alone application in the directory `dist`, run one of

        swipl -o hello_gui.exe --gui --directory=dist -c hello_gui.pl
                                                            (Windows)
        swipl -o hello_gui --directory=dist -c hello_gui.pl
                                                            (Linux, MacOS)

    After this, `dist` can be copied to a computer that runs the same OS
    but does not have SWI-Prolog installed.  Start the application using

        dist\hello_gui.exe                                  (Windows)
        dist/hello_gui                                      (Linux, MacOS)

    Notes:

      - On Windows, `--gui` avoids that the application opens a console.
      - On Linux, the target must have the X11 or Wayland and OpenGL
        libraries installed.
      - On MacOS, the result is an executable rather than an application
        bundle (`.app`).

    See hello.pl for a commandline application.
*/

:- module(hello_gui, []).
:- use_module(library(main)).
:- use_module(library(pce)).

% Call main/0 if the program is started.  main/0 calls main/1 with the
% commandline arguments and terminates the process if main/1 is done.

:- initialization(main, main).

main([Name]) :-
    !,
    hello(Name).
main(_) :-
    hello(world).

%   Open a window and wait until the user clicks _Quit_ or closes it.

hello(Name) :-
    new(D, dialog('Hello')),
    send(D, append, label(message, string('Hello, %s!', Name))),
    send(D, append, button(quit, message(D, return, quit))),
    send(D, done_message, message(D, return, quit)),
    get(D, confirm, _),
    send(D, destroy).
