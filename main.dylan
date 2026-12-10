Module: drmg4

define function main () => ()
  let examples = #("-7",
                   "\"hello DRMG4\"",
                   "{+ 1 {* 2 3}}",
                   "{if {equal? 3 3} \"same\" \"different\"}",
                   "{% x y -> {+ x y}}",
                   "{{% -> 42}}",
                   "{local [x = 5] in {+ x 2}}",
                   "{local [apply-twice = {% f x -> {f {f x}}}] in {apply-twice {% n -> {+ n 1}} 5}}");

  for (code in examples)
    format-out("Code: %s\n", code);
    print-ast(parse(code));
    format-out("\n");
  end for;
end function;

main();
