Module: drmg4

// The concrete syntax of the DRMG4 language with these additional features can be captured with the following EBNF:
// ‹expr> ::= 
//          | ‹num›
//          | ‹id›
//          | ‹string›
//          | { if ‹expr› ‹expr› ‹expr› }
//          | { local [‹id› = ‹expr›]* do ‹expr› }
//          | { % ‹id›* -> ‹expr› }
//          | { ‹expr› ‹expr›* }
// ... where an id is not if, =, local, %, -> or do.

/*
    Some notes on the structure:
    - Instead of a type-alias, we create an abstract class for expr-c, then have all the AST types extend from it
        - Could use type-union with a constant as well, but classes extend from object anyways, so might as well make them all 
          extend from a specific parent class
    - Dylan has no struct type, so we used Classes to represent AST structure instead
    - Lists in Dylan don't reinforce types, so we are using limited vectors instead (doesn't have the be stretchy-vector for AST)
    - All fields (identified with the slot keyword) require SOMETHING to be there, so using required-init-keyword forces that 
      to happen
    - Also, naming convention is kebab-case (not used to it lol)

    Some notes on types:
    - Symbol types are represented using #"" (for example, #"hi" could be translated to the symbol 'hi in Racket)

    Example on instantiating a class (useful for the parser, if we get there)
    - let Num-C = make(<num-c>, num: 5);
*/

define abstract class <expr-c> (<object>)
end class;

define constant <symbol-vector> = limited(<vector>, of: <symbol>);

define constant <expr-c-vector> = limited(<vector>, of: <expr-c>);

define class <num-c> (<expr-c>)
    slot num :: <real>,
        required-init-keyword: #"num";
end class;

define class <id-c> (<expr-c>)
    slot id :: <symbol>,
        required-init-keyword: #"id";
end class;

define class <str-c> (<expr-c>)
    slot str :: <string>,
        required-init-keyword: #"str";
end class;

define class <if-c> (<expr-c>)
    slot cond :: <expr-c>,
        required-init-keyword: #"cond";
    slot th :: <expr-c>,
        required-init-keyword: #"th";
    slot el :: <expr-c>,
        required-init-keyword: #"el";
end class;

define class <lam-c> (<expr-c>)
    slot args :: <symbol-vector>,
        required-init-keyword: #"args";
    slot body :: <expr-c>,
        required-init-keyword: #"body";
end class;

define class <app-c> (<expr-c>)
    slot func :: <expr-c>,
        required-init-keyword: #"func";
    slot args :: <expr-c-vector>,
        required-init-keyword: #"args";
end class;
