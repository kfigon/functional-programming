# common lisp

[book](https://gigamonkeys.com/book/)

use makefile to run things
```
make repl
make run FILE=foo.lisp
```

in repl, we can use function to refresh definitions 
```
(load "filename")
(load (compile-file "filename"))
```

# todos
* [x] loop
    * [x] https://gigamonkeys.com/book/loop-for-black-belts
    * [x] https://www.youtube.com/watch?v=i4tmF_1nZng
* [ ] bencode ser/deser
* [ ] lists
* [ ] reduce, strings
* [ ] macros
* [ ] conditions
* [ ] html library
* [ ] testing framework [link](https://gigamonkeys.com/book/practical-building-a-unit-test-framework)
