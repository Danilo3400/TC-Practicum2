
tests/parser_tests/
 - given_programs/Add etc.arrow
 - properties/
    - [PropertyName_$points]*/
        - should_parse/
            - [TestCaseName].arrow
        - should_fail/
            - [TestCaseName].arrow


- Given programs


# Properties (Test with and without)
- Allow empty program
- Allow empty cmds
- Rule requires arrow (with and without arrow)
- Rule ends with period ()
- Commands are seperated with a comma
- Multi-term commands always are either turn or case.
- turn is always followed by valid direction
- case is always followed by valid direction
- case of has end
- case of can nest
- alts are always followed by end
- alts are seperated by semicolon
- alt has valid pattern
- alt has arrow
- alt requires arrow
- alt has zero or more commands
