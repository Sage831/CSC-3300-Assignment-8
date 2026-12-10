Module: drmg4

// ---------------------------------------------------------------------
// Values (minimal definitions so apply-prim stands alone; move or merge
// into the shared value definitions if someone else already wrote them)

define abstract class <value> (<object>)
end class;

define class <num-v> (<value>)
    slot num-val :: <real>, required-init-keyword: #"num";
end class;

define class <bool-v> (<value>)
    slot bool-val :: <boolean>, required-init-keyword: #"bool";
end class;

define class <str-v> (<value>)
    slot str-val :: <string>, required-init-keyword: #"str";
end class;

// a primitive operator, known by its name (a symbol like #"+")
define class <prim-v> (<value>)
    slot prim-name :: <symbol>, required-init-keyword: #"name";
end class;

// ---------------------------------------------------------------------
// serialize: value -> string (only what apply-prim needs for error messages)

define method serialize (v :: <num-v>) => (s :: <string>)
    number-to-string(v.num-val)
end method;

define method serialize (v :: <bool-v>) => (s :: <string>)
    if (v.bool-val) "true" else "false" end
end method;

define method serialize (v :: <str-v>) => (s :: <string>)
    concatenate("\"", v.str-val, "\"")
end method;

define method serialize (v :: <prim-v>) => (s :: <string>)
    "#<primop>"
end method;

// ---------------------------------------------------------------------
// apply-prim: apply a primitive operator to already-evaluated arguments.
// name: a symbol, args: a sequence of <value>s. Signals an error (all
// messages start with "DRMG") on bad arguments or an unknown primitive.

define constant $prim-names = #(#"+", #"-", #"*", #"/", #"<=",
                                #"strlen", #"substring", #"equal?", #"error");

// equal? on values: primitives are never equal to anything
define method values-equal? (a :: <value>, b :: <value>) => (r :: <boolean>)
    #f
end method;
define method values-equal? (a :: <num-v>, b :: <num-v>) => (r :: <boolean>)
    a.num-val = b.num-val
end method;
define method values-equal? (a :: <bool-v>, b :: <bool-v>) => (r :: <boolean>)
    a.bool-val == b.bool-val
end method;
define method values-equal? (a :: <str-v>, b :: <str-v>) => (r :: <boolean>)
    a.str-val = b.str-val
end method;

define function divide (a :: <real>, b :: <real>) => (r :: <real>)
    if (b = 0)
        error("DRMG division by zero: (/ %d 0)", a);
    elseif (instance?(a, <integer>) & instance?(b, <integer>))
        // exact when it divides evenly, otherwise fall back to a float
        // (Dylan has no built-in rational type)
        if (modulo(a, b) = 0)
            floor/(a, b)
        else
            as(<double-float>, a) / as(<double-float>, b)
        end if
    else
        a / b
    end if
end function;

define function bad-args (name :: <symbol>, args :: <sequence>)
    error("DRMG bad arguments to primitive %s: %s", name,
          map(serialize, args));
end function;

define function apply-prim (name :: <symbol>, args :: <sequence>) => (v :: <value>)
    let n = size(args);
    if (~member?(name, $prim-names))
        error("DRMG unknown primitive %s", name);
    end if;
    select (name)
        #"+", #"-", #"*", #"/", #"<=" =>
            if (n = 2 & instance?(args[0], <num-v>) & instance?(args[1], <num-v>))
                let a = args[0].num-val;
                let b = args[1].num-val;
                select (name)
                    #"+"  => make(<num-v>, num: a + b);
                    #"-"  => make(<num-v>, num: a - b);
                    #"*"  => make(<num-v>, num: a * b);
                    #"/"  => make(<num-v>, num: divide(a, b));
                    #"<=" => make(<bool-v>, bool: a <= b);
                end select
            else
                bad-args(name, args)
            end if;
        #"strlen" =>
            if (n = 1 & instance?(args[0], <str-v>))
                make(<num-v>, num: size(args[0].str-val))
            else
                bad-args(name, args)
            end if;
        #"substring" =>
            if (n = 3 & instance?(args[0], <str-v>)
                  & instance?(args[1], <num-v>) & instance?(args[2], <num-v>))
                let s = args[0].str-val;
                let start = args[1].num-val;
                let stop = args[2].num-val;
                if (instance?(start, <integer>) & instance?(stop, <integer>)
                      & 0 <= start & start <= stop & stop <= size(s))
                    make(<str-v>, str: copy-sequence(s, start: start, end: stop))
                else
                    error("DRMG bad substring range: (substring %s %s %s)",
                          serialize(args[0]), start, stop)
                end if
            else
                bad-args(name, args)
            end if;
        #"equal?" =>
            if (n = 2)
                make(<bool-v>, bool: values-equal?(args[0], args[1]))
            else
                bad-args(name, args)
            end if;
        #"error" =>
            if (n = 1)
                error("DRMG user-error %s", serialize(args[0]))
            else
                bad-args(name, args)
            end if;
    end select
end function;

// ---------------------------------------------------------------------
// Tests (plain checks; swap for testworks if the team uses it)

define function check-prim (label :: <string>, got :: <value>, expected :: <string>)
    unless (serialize(got) = expected)
        format-out("FAIL %s: got %s, expected %s\n", label, serialize(got), expected);
    end unless;
end function;

define function check-prim-error (label :: <string>, thunk :: <function>)
    block ()
        thunk();
        format-out("FAIL %s: expected an error\n", label);
    exception (<error>)
        #f
    end block;
end function;

define function mk-num (n :: <real>) => (v :: <num-v>) make(<num-v>, num: n) end function;
define function mk-str (s :: <string>) => (v :: <str-v>) make(<str-v>, str: s) end function;

define function run-apply-prim-tests ()
    check-prim("+", apply-prim(#"+", list(mk-num(4), mk-num(5))), "9");
    check-prim("-", apply-prim(#"-", list(mk-num(4), mk-num(5))), "-1");
    check-prim("*", apply-prim(#"*", list(mk-num(4), mk-num(5))), "20");
    check-prim("/ exact", apply-prim(#"/", list(mk-num(10), mk-num(5))), "2");
    check-prim("<= true", apply-prim(#"<=", list(mk-num(1), mk-num(2))), "true");
    check-prim("<= false", apply-prim(#"<=", list(mk-num(3), mk-num(2))), "false");
    check-prim("strlen", apply-prim(#"strlen", list(mk-str("hello"))), "5");
    check-prim("substring",
               apply-prim(#"substring", list(mk-str("hello"), mk-num(1), mk-num(3))), "\"el\"");
    check-prim("equal? nums", apply-prim(#"equal?", list(mk-num(2), mk-num(2))), "true");
    check-prim("equal? mixed", apply-prim(#"equal?", list(mk-num(2), mk-str("2"))), "false");
    check-prim("equal? strs", apply-prim(#"equal?", list(mk-str("a"), mk-str("a"))), "true");
    check-prim-error("div by zero", method () apply-prim(#"/", list(mk-num(1), mk-num(0))) end);
    check-prim-error("bad types", method () apply-prim(#"+", list(mk-num(1), mk-str("a"))) end);
    check-prim-error("wrong arity", method () apply-prim(#"+", list(mk-num(1))) end);
    check-prim-error("bad substring", method () apply-prim(#"substring", list(mk-str("hi"), mk-num(1), mk-num(5))) end);
    check-prim-error("error prim", method () apply-prim(#"error", list(mk-str("boom"))) end);
    check-prim-error("unknown prim", method () apply-prim(#"foo", list(mk-num(1))) end);
end function;
