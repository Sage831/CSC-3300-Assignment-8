
define method interp (expression :: <ExprC>, environment :: <list>) => (result :: <value>)
    select (expression by instance?)
        <NumC> =>
            make(<NumV>, num: expression.num);
        <StrC> =>
            make(<StrV>, str: expression.str);
        <IdC> =>
            lookup(expression.symb, environment);
        <LamC> =>
            make(<CloV>,
                parameters: expression.parameters,
                body: expression.body,
                environment: environment);
        <IfC> =>
            let condition-value = interp(expression.condition, environment);

            select (condition-value by instance?)
                <BoolV> =>
                if (condition-value.bool)
                    interp(expression.cond-true, environment)
                else
                    interp(expression.cond-false, environment)
                end if;

                otherwise =>
                error("DRMG4 not a boolean");
            end select;
        <AppC> =>
            let function-value = interp(expression.function, environment);
            let input-values =
                map(method (input)
                    interp(input, environment)
                    end method,
                    expression.inputs);

            select (function-value by instance?)
            <CloV> =>
            let parameters = function-value.parameters;
            if (size(parameters) ~= size(input-values))
                error("DRMG4 wrong number of arguments");
            else
                let new-bindings =
                map(method (parameter, input-value)
                        make(<Binding>,
                            symb: parameter,
                            value: input-value)
                    end method,
                    parameters,
                    input-values);

                let new-environment =
                concatenate(new-bindings, function-value.environment);

                interp(function-value.body, new-environment);
            end if;

            <PrimV> =>
            apply-primitive(function-value.symb, input-values);

            otherwise =>
            error("DRMG4 attempted to apply non-function");
        end select;

        otherwise =>
        error("DRMG4 unknown expression type");

    end select;

    end method interp;


assert(serialize(interp(make(<num-c>, num: 42), list())) = "42");
assert(serialize(interp(make(<num-c>, num: -7), list())) = "-7");
assert(serialize(interp(make(<str-c>, str: "hello"), list())) = "\"hello\"");