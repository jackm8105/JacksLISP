# JacksLISP
Repo for CS3210 project 3

jack_project3.lisp	All required functions and their helper functions (sections 3–7).
tests.lisp	Test cases and their results.
README.md	This file.

tests.lisp loads the project file from the same folder, so keep the files together. If the project file is renamed, change the *project-file* line at the top of tests.lisp to match.

Requirements
SBCL (Steel Bank Common Lisp), tested with SBCL 2.2.9.
Optional: Emacs with SLIME for interactive use.

How to Run:
Run the tests from the command line

From the project folder:
sbcl --script tests.lisp

Each test prints the function name, the input, the expected result, the actual result, and PASS or FAIL. The last line is a summary of passed and failed tests. The exit code is 0 if every test passes and 1 otherwise.

Run functions interactively (command line)
sbcl
* (load "<Your Team Name>_project3.lisp")
* (merge-sort '(2 1 5 0) #'<)
(0 1 2 5)
* (quit)

  
Run functions interactively (Emacs with SLIME)
Start SLIME with M-x slime.
Open the project file with C-x C-f.
Compile and load it with C-c C-k.
Switch to the REPL with C-c C-z and call any function, for example:
lisp
(merge-sort '(3 1 3 2) #'<)
