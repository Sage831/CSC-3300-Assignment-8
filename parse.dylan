Module: drmg4

// tokenizer + parser for DRMG4 -> <expr-c> AST.

// Splits DRMG4 code into a flat vector of token strings:
// "{", "}", "[", "]", "\"...\"", or words like "local", "+", "42".
define function tokenize (src :: <string>) => (tokens :: <stretchy-vector>)
  let tokens = make(<stretchy-vector>);
  let i :: <integer> = 0;
  let len :: <integer> = src.size;

  while (i < len)
    let ch = src[i];
    case
      ch == ' ' | ch == '\t' | ch == '\n' | ch == '\r' =>
        i := i + 1;
      ch == '{' | ch == '}' | ch == '[' | ch == ']' =>
        add!(tokens, copy-sequence(src, start: i, end: i + 1));
        i := i + 1;
      ch == '"' =>
        let start = i;
        i := i + 1;
        while (i < len & src[i] ~= '"')
          i := i + 1;
        end while;
        if (i = len)
          error("DRMG unterminated string literal in %=", src);
        end if;
        i := i + 1; // include closing '"'
        add!(tokens, copy-sequence(src, start: start, end: i));
      otherwise =>
        let start = i;
        while (i < len
               & src[i] ~= ' ' & src[i] ~= '\t' & src[i] ~= '\n' & src[i] ~= '\r'
               & src[i] ~= '{' & src[i] ~= '}' & src[i] ~= '[' & src[i] ~= ']'
               & src[i] ~= '"')
          i := i + 1;
        end while;
        add!(tokens, copy-sequence(src, start: start, end: i));
    end case;
  end while;

  tokens
end function;

// Checks if a token string starts like an integer (e.g. "42" or "-7").
define function number-token? (tok :: <string>) => (num? :: <boolean>)
  let c0 = tok[0];
  (c0 >= '0' & c0 <= '9')
    | (tok.size > 1 & c0 == '-' & tok[1] >= '0' & tok[1] <= '9')
end function;

define function reserved-token? (tok :: <string>) => (reserved? :: <boolean>)
  member?(tok, #("if", "=", "local", "%", "->", "in", "{", "}", "[", "]"),
          test: \=)
end function;

// Parses a DRMG4 source string into a root <expr-c> AST node.
define function parse (src :: <string>) => (expr :: <expr-c>)
  let tokens = tokenize(src);
  let pos :: <integer> = 0;

  local method peek (#key expected = "a token") => (t :: <string>)
          if (pos = tokens.size)
            error("DRMG unexpected end of input, expected %s in %=", expected, src);
          end if;
          tokens[pos]
        end,
        method next! () => (t :: <string>)
          let t = peek();
          pos := pos + 1;
          t
        end,
        method expect! (expected :: <string>) => ()
          let tok = peek(expected: expected);
          unless (tok = expected)
            error("DRMG expected %=, got %= in %=", expected, tok, src);
          end unless;
          next!();
        end,
        method add-name! (names :: <stretchy-vector>, role :: <string>) => ()
          let tok = next!();
          if (reserved-token?(tok) | number-token?(tok) | tok[0] == '"')
            error("DRMG expected an identifier for %s, got %= in %=", role, tok, src);
          end if;
          let name = as(<symbol>, tok);
          if (member?(name, names))
            error("DRMG duplicate %s %= in %=", role, tok, src);
          end if;
          add!(names, name);
        end,
        method parse-expr () => (e :: <expr-c>)
          let tok = next!();
          case
            tok = "{" =>
              let head = peek();
              case
                // { if <cond> <th> <el> }
                head = "if" =>
                  next!(); // skip "if"
                  let c = parse-expr();
                  let t = parse-expr();
                  let e = parse-expr();
                  expect!("}");
                  make(<if-c>, cond: c, th: t, el: e);

                // { % <id>* -> <body> }
                head = "%" =>
                  next!(); // skip "%"
                  let params = make(<stretchy-vector>);
                  while (peek(expected: "a parameter or '->'") ~= "->")
                    add-name!(params, "parameter");
                  end while;
                  next!(); // skip "->"
                  let body = parse-expr();
                  expect!("}");
                  make(<lam-c>, args: as(<symbol-vector>, params), body: body);

                // { local [ <id> = <expr> ]* in <body> }  (desugared)
                head = "local" =>
                  next!(); // skip "local"
                  let names = make(<stretchy-vector>);
                  let rhss = make(<stretchy-vector>);
                  while (peek(expected: "'[' or 'in'") = "[")
                    next!(); // skip "["
                    add-name!(names, "local binding");
                    expect!("=");
                    add!(rhss, parse-expr());
                    expect!("]");
                  end while;
                  expect!("in");
                  let body = parse-expr();
                  expect!("}");
                  let lam = make(<lam-c>,
                                 args: as(<symbol-vector>, names),
                                 body: body);
                  make(<app-c>, func: lam, args: as(<expr-c-vector>, rhss));

                // { <func> <arg>* }
                otherwise =>
                  let fn = parse-expr();
                  let args = make(<stretchy-vector>);
                  while (peek() ~= "}")
                    add!(args, parse-expr());
                  end while;
                  next!(); // skip "}"
                  make(<app-c>, func: fn, args: as(<expr-c-vector>, args));
              end case;

            // String literal: strip surrounding quotes
            tok[0] == '"' =>
              make(<str-c>, str: copy-sequence(tok, start: 1, end: tok.size - 1));

            // Integer literal
            number-token?(tok) =>
              let (n, stop) = block ()
                string-to-integer(tok)
              exception (err :: <arithmetic-error>)
                error("DRMG integer out of range %= in %=", tok, src)
              end block;
              unless (stop = tok.size)
                error("DRMG invalid integer %= in %=", tok, src);
              end unless;
              make(<num-c>, num: n);

            // Identifier
            otherwise =>
              if (reserved-token?(tok))
                error("DRMG expected an expression, got %= in %=", tok, src);
              end if;
              make(<id-c>, id: as(<symbol>, tok));
          end case
        end;

  let expr = parse-expr();
  if (pos < tokens.size)
    error("DRMG unexpected trailing token %= in %=", peek(), src);
  end if;
  expr
end function;
