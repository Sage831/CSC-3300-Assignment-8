Module: drmg4

// prints out the AST
define function write-ast (expr :: <expr-c>) => ()
  select (expr by instance?)
    <num-c> =>
      format-out("(NumC %=)", expr.num);
    <id-c> =>
      format-out("(IdC '%s)", as(<string>, expr.id));
    <str-c> =>
      format-out("(StrC %=)", expr.str);
    <if-c> =>
      format-out("(IfC ");
      write-ast(expr.cond);
      format-out(" ");
      write-ast(expr.th);
      format-out(" ");
      write-ast(expr.el);
      format-out(")");
    <lam-c> =>
      format-out("(LamC '(");
      for (param in expr.args, index from 0)
        unless (index = 0)
          format-out(" ");
        end unless;
        format-out("%s", as(<string>, param));
      end for;
      format-out(") ");
      write-ast(expr.body);
      format-out(")");
    <app-c> =>
      format-out("(AppC ");
      write-ast(expr.func);
      format-out(" (list");
      for (arg in expr.args)
        format-out(" ");
        write-ast(arg);
      end for;
      format-out("))");
  end select;
end function;

define function print-ast (expr :: <expr-c>) => ()
  write-ast(expr);
  format-out("\n");
end function;
