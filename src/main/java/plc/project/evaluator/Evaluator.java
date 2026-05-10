package plc.project.evaluator;

import plc.project.parser.Ast;

import java.util.List;
import java.util.Optional;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.MathContext;
import java.util.ArrayList;
import java.util.Objects;


public final class Evaluator implements Ast.Visitor<RuntimeValue, EvaluateException> {

    private Scope scope;

    public Evaluator(Scope scope) {
        this.scope = scope;
    }

    public Scope getScope() {
        return scope;
    }

    private static final class Return extends RuntimeException {
        private final RuntimeValue value;

        private Return(RuntimeValue value) {
            this.value = value;
        }
    }

    @Override
    public RuntimeValue visit(Ast.Source ast) throws EvaluateException {
        RuntimeValue value = new RuntimeValue.Primitive(null);
        try {
            for(var stmt : ast.statements()) {
                value = visit(stmt);
            }
            return value;
        }
        catch (Return r) {
            throw new EvaluateException("not in function", ast);
        }
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Let ast) throws EvaluateException {
        RuntimeValue value;

        if (ast.value().isPresent()) {
            value = visit(ast.value().get());
        }
        else{
            value = new RuntimeValue.Primitive(null);
        }

        try{
            scope.define(ast.name(), value);
        }
        catch (IllegalStateException e) {
            throw new EvaluateException("already defined", ast);
        }

        return value;
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Def ast) throws EvaluateException {
        Scope definingScope = scope;
        RuntimeValue.Function function = new RuntimeValue.Function(ast.name(), arguments -> {
            if (arguments.size() != ast.parameters().size()) {
                throw new EvaluateException("incorrect num arguments", ast);
            }
            Scope previous = scope;
            try{
                scope = new Scope(definingScope);

                // define parameters
                for (int i = 0; i < ast.parameters().size(); i++) {
                    String name = ast.parameters().get(i);
                    RuntimeValue value = arguments.get(i);
                    scope.define(name, value);
                }

                for (Ast.Stmt stmt : ast.body()) {
                    visit(stmt);
                }

                return new RuntimeValue.Primitive(null);

            }
            catch (Return r) {
                return r.value;
            }
            finally {
                scope = previous;
            }
        });

        try{
            scope.define(ast.name(), function);
        }
        catch (IllegalStateException e){
            throw new EvaluateException("already defined", ast);
        }

        return function;
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.If ast) throws EvaluateException {
        RuntimeValue conditionValue = visit(ast.condition());

        Optional<Boolean> maybeBool = requireType(conditionValue, Boolean.class);
        if (maybeBool.isEmpty()) {
            throw new EvaluateException("condition must be boolean", ast.condition());
        }

        boolean condition = maybeBool.get();
        Scope previous = scope;

        try {
            scope = new Scope(previous);

            RuntimeValue result = new RuntimeValue.Primitive(null);

            if (condition) {
                for (Ast.Stmt stmt : ast.thenBody()) {
                    result = visit(stmt);
                }
            }
            else {
                for (Ast.Stmt stmt : ast.elseBody()) {
                    result = visit(stmt);
                }
            }
            return result;
        }
        finally {
            scope = previous;
        }
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.For ast) throws EvaluateException {
        RuntimeValue iterableValue = visit(ast.expression());

        Optional<RuntimeValue.Primitive> maybePrimitive =
                requireType(iterableValue, RuntimeValue.Primitive.class);

        if (maybePrimitive.isEmpty()) {
            throw new EvaluateException("For expression not iter", ast.expression());
        }

        Object raw = maybePrimitive.get().value();

        if (!(raw instanceof Iterable<?>)) {
            throw new EvaluateException("For expression not iter", ast.expression());
        }

        Iterable<?> iterable = (Iterable<?>) raw;
        for (Object item : iterable) {
            if (!(item instanceof RuntimeValue)) {
                throw new EvaluateException("must contain RuntimeValue", ast);
            }

            RuntimeValue value = (RuntimeValue) item;
            Scope previous = scope;
            try {
                scope = new Scope(previous);
                scope.define(ast.name(), value);

                for (Ast.Stmt stmt : ast.body()) {
                    visit(stmt);
                }

            }
            finally {
                scope = previous;
            }
        }
        return new RuntimeValue.Primitive(null);
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Return ast) throws EvaluateException {
        RuntimeValue value;

        if (ast.value().isPresent()) {
            value = visit(ast.value().get());
        }
        else{
            value = new RuntimeValue.Primitive(null);
        }
        throw new Return(value);
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Expression ast) throws EvaluateException {
        return visit(ast.expression());
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Assignment ast) throws EvaluateException {
        if (ast.expression() instanceof Ast.Expr.Variable variable) {
            if (scope.resolve(variable.name()).isEmpty()) {
                throw new EvaluateException("undefined variable", ast.expression());
            }

            RuntimeValue value = visit(ast.value());
            scope.assign(variable.name(), value);
            return value;
        }
        else if (ast.expression() instanceof Ast.Expr.Property property) {
            RuntimeValue receiver = visit(property.receiver());

            Optional<RuntimeValue.ObjectValue> maybeObject =
                    requireType(receiver, RuntimeValue.ObjectValue.class);

            if (maybeObject.isEmpty()) {
                throw new EvaluateException("receiver must be object", property.receiver());
            }

            RuntimeValue.ObjectValue object = maybeObject.get();

            if (object.scope().resolve(property.name()).isEmpty()) {
                throw new EvaluateException("undefined property", ast.expression());
            }

            RuntimeValue value = visit(ast.value());
            object.scope().assign(property.name(), value);
            return value;
        }
        else {
            throw new EvaluateException("invalid assignment target", ast.expression());
        }
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Literal ast) throws EvaluateException {
        return new RuntimeValue.Primitive(ast.value());
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Group ast) throws EvaluateException {
        return visit(ast.expression());
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Binary ast) throws EvaluateException{
        String op = ast.operator();

        if (op.equals("AND")) {
            Boolean left = requireType(visit(ast.left()), Boolean.class).orElseThrow(() -> new EvaluateException("left must be bool", ast.left()));

            if (!left) {
                return new RuntimeValue.Primitive(false);
            }

            Boolean right = requireType(visit(ast.right()), Boolean.class).orElseThrow(() -> new EvaluateException("right must be bool", ast.right()));
            return new RuntimeValue.Primitive(right);
        }

        if (op.equals("OR")) {
            Boolean left = requireType(visit(ast.left()), Boolean.class).orElseThrow(() -> new EvaluateException("left must be bool", ast.left()));
            if (left) {
                return new RuntimeValue.Primitive(true);
            }

            Boolean right = requireType(visit(ast.right()), Boolean.class).orElseThrow(() -> new EvaluateException("right must be boolean", ast.right()));
            return new RuntimeValue.Primitive(right);
        }

        if (op.equals("+")) {
            RuntimeValue leftValue = visit(ast.left());

            Optional<String> leftString = requireType(leftValue, String.class);
            if (leftString.isPresent()) {
                RuntimeValue rightValue = visit(ast.right());
                return new RuntimeValue.Primitive(leftString.get() + rightValue.print());
            }

            Optional<BigInteger> leftInteger = requireType(leftValue, BigInteger.class);
            if (leftInteger.isPresent()) {
                RuntimeValue rightValue = visit(ast.right());

                Optional<String> rightString = requireType(rightValue, String.class);
                if (rightString.isPresent()) {
                    return new RuntimeValue.Primitive(leftValue.print() + rightString.get());
                }

                Optional<BigInteger> rightInteger = requireType(rightValue, BigInteger.class);
                if (rightInteger.isPresent()) {
                    return new RuntimeValue.Primitive(leftInteger.get().add(rightInteger.get()));
                }

                throw new EvaluateException("invalid right operand", ast.right());
            }

            Optional<BigDecimal> leftDecimal = requireType(leftValue, BigDecimal.class);
            if (leftDecimal.isPresent()) {
                RuntimeValue rightValue = visit(ast.right());
                BigDecimal rightDecimal = requireType(rightValue, BigDecimal.class)
                        .orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));
                return new RuntimeValue.Primitive(leftDecimal.get().add(rightDecimal));
            }

            throw new EvaluateException("invalid left operand", ast.left());
        }

        if (op.equals("-")) {
            BigInteger left = requireType(visit(ast.left()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid left operand", ast.left()));
            BigInteger right = requireType(visit(ast.right()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));
            return new RuntimeValue.Primitive(left.subtract(right));
        }

        if (op.equals("*")) {
            BigInteger left = requireType(visit(ast.left()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid left operand", ast.left()));
            BigInteger right = requireType(visit(ast.right()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));
            return new RuntimeValue.Primitive(left.multiply(right));
        }

        if (op.equals("/")) {
            RuntimeValue leftValue = visit(ast.left());

            Optional<BigInteger> leftInteger = requireType(leftValue, BigInteger.class);
            if (leftInteger.isPresent()) {
                BigInteger right = requireType(visit(ast.right()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));

                if (right.equals(BigInteger.ZERO)) {
                    throw new EvaluateException("divide by zero", ast.right());
                }

                return new RuntimeValue.Primitive(leftInteger.get().divide(right));
            }

            Optional<BigDecimal> leftDecimal = requireType(leftValue, BigDecimal.class);
            if (leftDecimal.isPresent()) {
                BigDecimal right = requireType(visit(ast.right()), BigDecimal.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));

                if (right.compareTo(BigDecimal.ZERO) == 0) {
                    throw new EvaluateException("divide by zero", ast.right());
                }
                return new RuntimeValue.Primitive(leftDecimal.get().divide(right, 1, java.math.RoundingMode.HALF_EVEN));
            }

            throw new EvaluateException("invalid left operand", ast.left());
        }

        if (op.equals("<")) {
            BigInteger left = requireType(visit(ast.left()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid left operand", ast.left()));
            BigInteger right = requireType(visit(ast.right()), BigInteger.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));
            return new RuntimeValue.Primitive(left.compareTo(right) < 0);
        }

        if (op.equals("==")) {
            RuntimeValue.Primitive left = requireType(visit(ast.left()), RuntimeValue.Primitive.class).orElseThrow(() -> new EvaluateException("invalid left operand", ast.left()));
            RuntimeValue.Primitive right = requireType(visit(ast.right()), RuntimeValue.Primitive.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));
            return new RuntimeValue.Primitive(Objects.equals(left.value(), right.value()));
        }

        if (op.equals("!=")) {
            RuntimeValue.Primitive left = requireType(visit(ast.left()), RuntimeValue.Primitive.class).orElseThrow(() -> new EvaluateException("invalid left operand", ast.left()));
            RuntimeValue.Primitive right = requireType(visit(ast.right()), RuntimeValue.Primitive.class).orElseThrow(() -> new EvaluateException("invalid right operand", ast.right()));

            return new RuntimeValue.Primitive(!Objects.equals(left.value(), right.value()));
        }

        throw new EvaluateException("Unsupported operator", ast);
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Variable ast) throws EvaluateException {
        Optional<RuntimeValue> value = scope.resolve(ast.name());

        if (value.isEmpty()) {
            throw new EvaluateException("undefined variable.", ast);
        }
        return value.get();
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Property ast) throws EvaluateException {
        RuntimeValue receiver = visit(ast.receiver());

        Optional<RuntimeValue.ObjectValue> maybeObject =
                requireType(receiver, RuntimeValue.ObjectValue.class);

        if (maybeObject.isEmpty()) {
            throw new EvaluateException("rciever must be object", ast.receiver());
        }

        RuntimeValue.ObjectValue object = maybeObject.get();

        Optional<RuntimeValue> value = object.scope().resolve(ast.name());

        if (value.isEmpty()) {
            throw new EvaluateException("undefined property", ast);
        }
        return value.get();
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Function ast) throws EvaluateException {
        RuntimeValue.Function function = requireType(
                scope.resolve(ast.name()).orElseThrow(() -> new EvaluateException("undefined " + ast.name() + ast)),
                RuntimeValue.Function.class
        ).orElseThrow(() -> new EvaluateException(ast.name() + " is not a function", ast));

        List<RuntimeValue> arguments = new ArrayList<>();
        for (var argument : ast.arguments()) {
            arguments.add(visit(argument));
        }
        return function.definition().invoke(arguments);
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Method ast) throws EvaluateException {
        RuntimeValue receiver = visit(ast.receiver());
        RuntimeValue.ObjectValue object = requireType(receiver, RuntimeValue.ObjectValue.class)
                .orElseThrow(() -> new EvaluateException("must be object", ast.receiver()));

        RuntimeValue resolved = object.scope().resolve(ast.name())
                .orElseThrow(() -> new EvaluateException("undefined method", ast));

        RuntimeValue.Function function = requireType(resolved, RuntimeValue.Function.class)
                .orElseThrow(() -> new EvaluateException("not a method", ast));

        List<RuntimeValue> args = new ArrayList<>();
        args.add(object);
        for (Ast.Expr arg : ast.arguments()) {
            args.add(visit(arg));
        }

        return function.definition().invoke(args);
    }

    @Override
    public RuntimeValue visit(Ast.Expr.ObjectExpr ast) throws EvaluateException {
        Scope parentScope = scope;

        if (ast.name().isPresent()) {
            RuntimeValue prototypeValue = scope.resolve(ast.name().get()).orElseThrow(() -> new EvaluateException("undefined prototype", ast));
            RuntimeValue.ObjectValue prototype = requireType(prototypeValue, RuntimeValue.ObjectValue.class).orElseThrow(() -> new EvaluateException("prototype must be object", ast));
            parentScope = prototype.scope();
        }

        Scope objectScope = new Scope(parentScope);
        RuntimeValue.ObjectValue object = new RuntimeValue.ObjectValue(ast.name(), objectScope);

        for (Ast.Stmt.Let field : ast.fields()) {
            RuntimeValue value = field.value().isPresent()
                    ? visit(field.value().get())
                    : new RuntimeValue.Primitive(null);
            try{
                objectScope.define(field.name(), value);
            }
            catch (IllegalStateException e) {
                throw new EvaluateException("already defined", field);
            }
        }

        Scope methodDefiningScope = scope;

        for (Ast.Stmt.Def method : ast.methods()) {
            RuntimeValue.Function func = new RuntimeValue.Function(method.name(), args -> {
                Scope previous = scope;
                try {
                    scope = new Scope(methodDefiningScope);
                    scope.define("this", args.get(0));

                    for (int i = 0; i < method.parameters().size(); i++) {
                        scope.define(method.parameters().get(i), args.get(i + 1));
                    }

                    for (Ast.Stmt stmt : method.body()) {
                        visit(stmt);
                    }

                    return new RuntimeValue.Primitive(null);
                }
                catch (Return r) {
                    return r.value;
                }
                finally{
                    scope = previous;
                }
            });

            try{
                object.scope().define(method.name(), func);
            }
            catch (IllegalStateException e) {
                throw new EvaluateException("already defined", method);
            }
        }

        return object;
    }

    /**
     * Helper function for extracting RuntimeValues of specific types. If type
     * is a subclass of {@link RuntimeValue} the check applies to the value
     * itself, otherwise the value must be a {@link RuntimeValue.Primitive} and
     * the check applies to the primitive value.
     */
    private static <T> Optional<T> requireType(RuntimeValue value, Class<T> type) {
        Optional<Object> unwrapped = RuntimeValue.class.isAssignableFrom(type)
                ? Optional.of(value)
                : requireType(value, RuntimeValue.Primitive.class).map(RuntimeValue.Primitive::value);
        return (Optional<T>) unwrapped.filter(type::isInstance);
    }

    public static class Environment {

        public static RuntimeValue sqrt(List<RuntimeValue> arguments) throws EvaluateException {
            if (arguments.size() != 1) {
                throw new EvaluateException("sqrt expects an argument.");
            }

            BigDecimal value = requireType(arguments.get(0), BigDecimal.class).orElseThrow(() -> new EvaluateException("invalid type"));

            return new RuntimeValue.Primitive(value.sqrt(MathContext.DECIMAL128));
        }

        public static RuntimeValue range(List<RuntimeValue> arguments) throws EvaluateException {
            if (arguments.size() != 2) {
                throw new EvaluateException("range expects 2 arguments");
            }
            BigInteger start = requireType(arguments.get(0), BigInteger.class).orElseThrow();
            BigInteger end = requireType(arguments.get(1), BigInteger.class).orElseThrow();
            List<RuntimeValue> values = new ArrayList<>();
            for (BigInteger i = start; i.compareTo(end) < 0; i = i.add(BigInteger.ONE)) {
                values.add(new RuntimeValue.Primitive(i));
            }

            return new RuntimeValue.Primitive(values);
        }
    }
}