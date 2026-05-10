package plc.project.analyzer;

import plc.project.parser.Ast;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Optional;
import java.util.Set;

public final class Analyzer implements Ast.Visitor<Type, AnalyzeException> {

    private Context context;

    public Analyzer(Scope scope) {
        this.context = new Context(scope, Optional.empty(), new HashSet<>(), false);
    }

    public Context getContext() {
        return context;
    }

    @Override
    public Type visit(Ast.Source ast) throws AnalyzeException {
        Type type = Type.NIL;

        for (Ast.Stmt statement : ast.statements()) {
            type = visit(statement);
        }

        return type;
    }

    @Override
    public Type visit(Ast.Stmt.Let ast) throws AnalyzeException {
        Type type;

        if (ast.type().isPresent()) {
            String name = ast.type().get();
            type = resolveNamedType(name, ast);
        }
        else {
            if (ast.value().isPresent()) {
                type = visit(ast.value().get());
            }
            else{
                type = Type.DYNAMIC;
            }
        }

        if (ast.value().isPresent()) {
            Type valueType = visit(ast.value().get());

            if (!TypeHooks.isSubtypeOf(valueType, type)) {
                throw new AnalyzeException("not compatible with declared type", ast);
            }
        }

        try {
            context.scope().declare(ast.name(), type);
        }
        catch (IllegalStateException e) {
            throw new AnalyzeException(e.getMessage(), ast);
        }

        if (ast.value().isPresent()) {
            context.uninitialized().remove(ast.name());
        }
        else {
            context.uninitialized().add(ast.name());
        }
        return type;
    }

    @Override
    public Type visit(Ast.Stmt.Def ast) throws AnalyzeException {
        List<Type> parameterTypes = new ArrayList<>();

        for (Optional<String> parameterType : ast.parameterTypes()) {
            if (parameterType.isPresent()) {
                String name = parameterType.get();
                Type type = resolveNamedType(name, ast);
                parameterTypes.add(type);
            }
            else {
                parameterTypes.add(Type.DYNAMIC);
            }
        }

        Type returnType;
        if (ast.returnType().isPresent()) {
            String name = ast.returnType().get();
            returnType = resolveNamedType(name, ast);
        }
        else {
            returnType = Type.DYNAMIC;
        }

        Type.Function type = new Type.Function(parameterTypes, returnType);
        try{
            context.scope().declare(ast.name(), type);
        }
        catch (IllegalStateException e) {
            throw new AnalyzeException(e.getMessage(), ast);
        }

        Context parent = context;

        Context child = new Context(parent);
        child = new Context(
                child.scope(),
                Optional.of(type),
                new HashSet<>(),
                false
        );

        for (int i = 0; i < ast.parameters().size(); i++) {
            String name = ast.parameters().get(i);
            Type parameterType = parameterTypes.get(i);
            child.scope().declare(name, parameterType);
        }
        context = child;

        for (Ast.Stmt statement : ast.body()) {
            visit(statement);
        }
        if (!returnType.equals(Type.DYNAMIC) && !returnType.equals(Type.NIL) && !context.returns()) {
            throw new AnalyzeException("missing return", ast);
        }
        context = parent;
        return type;
    }

    @Override
    public Type visit(Ast.Stmt.If ast) throws AnalyzeException {
        Type type = visit(ast.condition());

        if (!TypeHooks.isSubtypeOf(type, Type.BOOLEAN)) {
            throw new AnalyzeException("BOOL", ast.condition());
        }

        Context parent = context;
        Context thenContext = new Context(parent);
        context = thenContext;
        for (Ast.Stmt statement : ast.thenBody()) {
            visit(statement);
        }

        thenContext = context;
        if (ast.elseBody().isEmpty()) {
            context = parent;
            Set<String> merged = new HashSet<>();
            for (String name : parent.uninitialized()) {
                merged.add(name);
            }
            for (String name : thenContext.uninitialized()) {
                if (!merged.contains(name)) {
                    merged.add(name);
                }
            }
            context.uninitialized().clear();
            context.uninitialized().addAll(merged);
            context.returns(false);
        }
        else {
            Context elseContext = new Context(parent);
            context = elseContext;

            for (Ast.Stmt statement : ast.elseBody()) {
                visit(statement);
            }
            elseContext = context;
            context = parent;
            context.merge(List.of(thenContext, elseContext));
        }
        return Type.DYNAMIC;
    }

    @Override
    public Type visit(Ast.Stmt.For ast) throws AnalyzeException {
        Type type = visit(ast.expression());

        if (!TypeHooks.isSubtypeOf(type, Type.ITERABLE)) {
            throw new AnalyzeException("must iter", ast.expression());
        }

        Context parent = context;
        Context child = new Context(parent);

        child.scope().declare(ast.name(), Type.INTEGER);

        context = child;

        for (Ast.Stmt statement : ast.body()) {
            visit(statement);
        }

        context = parent;

        return Type.NIL;
    }

    @Override
    public Type visit(Ast.Stmt.Return ast) throws AnalyzeException {
        if (context.function().isEmpty()) {
            throw new AnalyzeException("return cant appear outside a funct", ast);
        }

        Type type;

        if (ast.value().isPresent()) {
            type = visit(ast.value().get());
        }
        else{
            type = Type.NIL;
        }

        Type returnType = context.function().get().returns();

        if (!TypeHooks.isSubtypeOf(type, returnType)) {
            throw new AnalyzeException("return value isn't compatible", ast);
        }

        context.returns(true);
        return type;
    }

    @Override
    public Type visit(Ast.Stmt.Expression ast) throws AnalyzeException {
        return visit(ast.expression());
    }

    @Override
    public Type visit(Ast.Stmt.Assignment ast) throws AnalyzeException {
        Type valueType = visit(ast.value());

        if (ast.expression() instanceof Ast.Expr.Variable variable) {
            String name = variable.name();
            Type type = resolveRequired(name, variable);

            if (!TypeHooks.isSubtypeOf(valueType, type)) {
                throw new AnalyzeException("assigned value not compatible", ast);
            }

            context.uninitialized().remove(name);
            return type;
        } else if (ast.expression() instanceof Ast.Expr.Property property) {
            Type type = visit(property.receiver());

            if (type.equals(Type.DYNAMIC)) {
                return Type.DYNAMIC;
            }

            if (!(type instanceof Type.ObjectType objectType)) {
                throw new AnalyzeException("requires object receiver", property);
            }

            Type propertyType = resolveProperty(objectType, property.name(), property);

            if (!TypeHooks.isSubtypeOf(valueType, propertyType)) {
                throw new AnalyzeException("not compatible with type", ast);
            }

            return propertyType;
        }
        else {
            throw new AnalyzeException("not balid", ast.expression());
        }
    }

    @Override
    public Type visit(Ast.Expr.Literal ast) throws AnalyzeException {
        if (ast.value() == null) {
            return Type.NIL;
        } else if (ast.value() instanceof Boolean) {
            return Type.BOOLEAN;
        } else if (ast.value() instanceof BigInteger) {
            return Type.INTEGER;
        } else if (ast.value() instanceof BigDecimal) {
            return Type.DECIMAL;
        } else if (ast.value() instanceof Character) {
            return Type.CHARACTER;
        } else if (ast.value() instanceof String) {
            return Type.STRING;
        } else {
            throw new AssertionError(ast.value().getClass());
        }
    }

    @Override
    public Type visit(Ast.Expr.Group ast) throws AnalyzeException {
        Type type = visit(ast.expression());
        return type;
    }

    @Override
    public Type visit(Ast.Expr.Binary ast) throws AnalyzeException {
        Type leftType = visit(ast.left());
        Type rightType = visit(ast.right());

        if (ast.operator().equals("AND") || ast.operator().equals("OR")) {
            if (!TypeHooks.isSubtypeOf(leftType, Type.BOOLEAN) || !TypeHooks.isSubtypeOf(rightType, Type.BOOLEAN)) {
                throw new AnalyzeException("BOOL", ast);
            }
            return Type.BOOLEAN;
        }
        else if(
                ast.operator().equals("<") ||
                        ast.operator().equals("<=") ||
                        ast.operator().equals(">") ||
                        ast.operator().equals(">=")
        ) {
            if (!TypeHooks.isSubtypeOf(leftType, Type.COMPARABLE) || !TypeHooks.isSubtypeOf(rightType, Type.COMPARABLE)) {
                throw new AnalyzeException("comparison", ast);
            }

            boolean leftSubtypeRight = TypeHooks.isSubtypeOf(leftType, rightType);
            boolean rightSubtypeLeft = TypeHooks.isSubtypeOf(rightType, leftType);

            if (!leftSubtypeRight && !rightSubtypeLeft) {
                throw new AnalyzeException("not compatible comp", ast);
            }

            return Type.BOOLEAN;
        }
        else if (ast.operator().equals("==") || ast.operator().equals("!=")) {
            boolean leftSubtypeRight = TypeHooks.isSubtypeOf(leftType, rightType);
            boolean rightSubtypeLeft = TypeHooks.isSubtypeOf(rightType, leftType);

            if (!leftSubtypeRight && !rightSubtypeLeft) {
                throw new AnalyzeException("not compatible ==", ast);
            }

            return Type.BOOLEAN;
        }
        else if (ast.operator().equals("+")) {
            if (leftType.equals(Type.STRING) || rightType.equals(Type.STRING)) {
                return Type.STRING;
            } else if (leftType.equals(Type.INTEGER) && rightType.equals(Type.INTEGER)) {
                return Type.INTEGER;
            } else if (leftType.equals(Type.DECIMAL) && rightType.equals(Type.DECIMAL)) {
                return Type.DECIMAL;
            } else if (leftType.equals(Type.DYNAMIC) && rightType.equals(Type.DYNAMIC)) {
                return Type.DYNAMIC;
            } else if (leftType.equals(Type.DYNAMIC) && rightType.equals(Type.INTEGER)) {
                return Type.INTEGER;
            } else if (leftType.equals(Type.INTEGER) && rightType.equals(Type.DYNAMIC)) {
                return Type.INTEGER;
            } else if (leftType.equals(Type.DYNAMIC) && rightType.equals(Type.DECIMAL)) {
                return Type.DECIMAL;
            } else if (leftType.equals(Type.DECIMAL) && rightType.equals(Type.DYNAMIC)) {
                return Type.DECIMAL;
            } else {
                throw new AnalyzeException("invalid +", ast);
            }
        }
        else if (
                ast.operator().equals("-") ||
                        ast.operator().equals("*") ||
                        ast.operator().equals("/")
        ) {
            if (leftType.equals(Type.INTEGER) && rightType.equals(Type.INTEGER)) {
                return Type.INTEGER;
            } else if (leftType.equals(Type.DECIMAL) && rightType.equals(Type.DECIMAL)) {
                return Type.DECIMAL;
            } else if (leftType.equals(Type.DYNAMIC) && rightType.equals(Type.DYNAMIC)) {
                return Type.DYNAMIC;
            } else if (leftType.equals(Type.DYNAMIC) && rightType.equals(Type.INTEGER)) {
                return Type.INTEGER;
            } else if (leftType.equals(Type.INTEGER) && rightType.equals(Type.DYNAMIC)) {
                return Type.INTEGER;
            } else if (leftType.equals(Type.DYNAMIC) && rightType.equals(Type.DECIMAL)) {
                return Type.DECIMAL;
            } else if (leftType.equals(Type.DECIMAL) && rightType.equals(Type.DYNAMIC)) {
                return Type.DECIMAL;
            } else {
                throw new AnalyzeException("arithmetic operator", ast);
            }
        }
        else {
            throw new AnalyzeException("binary operator! " + ast.operator(), ast);
        }
    }

    @Override
    public Type visit(Ast.Expr.Variable ast) throws AnalyzeException {
        Type type = resolveRequired(ast.name(), ast);

        if (context.uninitialized().contains(ast.name())) {
            throw new AnalyzeException("uninitialized", ast);
        }
        return type;
    }

    @Override
    public Type visit(Ast.Expr.Property ast) throws AnalyzeException {
        Type type = visit(ast.receiver());

        if (type.equals(Type.DYNAMIC)) {
            return Type.DYNAMIC;
        }

        if (!(type instanceof Type.ObjectType objectType)) {
            throw new AnalyzeException("requires receiver", ast);
        }
        return resolveProperty(objectType, ast.name(), ast);
    }

    @Override
    public Type visit(Ast.Expr.Function ast) throws AnalyzeException {
        Type type = resolveRequired(ast.name(), ast);

        if (!(type instanceof Type.Function functionType)) {
            throw new AnalyzeException("not a funct", ast);
        }

        if (ast.arguments().size() != functionType.parameters().size()) {
            throw new AnalyzeException("needs more args", ast);
        }

        for (int i = 0; i < ast.arguments().size(); i++) {
            Ast.Expr argument = ast.arguments().get(i);
            Type argumentType = visit(argument);
            Type parameterType = functionType.parameters().get(i);

            if (!TypeHooks.isSubtypeOf(argumentType, parameterType)) {
                throw new AnalyzeException("missmatch", argument);
            }
        }
        return functionType.returns();
    }

    @Override
    public Type visit(Ast.Expr.Method ast) throws AnalyzeException {
        Type type = visit(ast.receiver());

        if (type.equals(Type.DYNAMIC)) {
            for (Ast.Expr argument : ast.arguments()) {
                visit(argument);
            }
            return Type.DYNAMIC;
        }

        if (!(type instanceof Type.ObjectType objectType)) {
            throw new AnalyzeException("needs receiver", ast);
        }

        Type methodType = resolveProperty(objectType, ast.name(), ast);

        if (!(methodType instanceof Type.Function functionType)) {
            throw new AnalyzeException("not a funct", ast);
        }

        if (ast.arguments().size() != functionType.parameters().size()) {
            throw new AnalyzeException("wrong amount of args", ast);
        }

        for (int i = 0; i < ast.arguments().size(); i++) {
            Ast.Expr argument = ast.arguments().get(i);
            Type argumentType = visit(argument);
            Type parameterType = functionType.parameters().get(i);

            if (!TypeHooks.isSubtypeOf(argumentType, parameterType)) {
                throw new AnalyzeException("type mismatch", argument);
            }
        }

        return functionType.returns();
    }

    @Override
    public Type visit(Ast.Expr.ObjectExpr ast) throws AnalyzeException {
        Scope scope = new Scope(null);
        Type.ObjectType type = new Type.ObjectType(ast.name(), scope);

        for (Ast.Stmt.Let field : ast.fields()) {
            Type fieldType;

            if (field.type().isPresent()) {
                String name = field.type().get();
                fieldType = resolveNamedType(name, field);
            }
            else {
                if (field.value().isPresent()) {
                    fieldType = visit(field.value().get());
                }
                else {
                    fieldType = Type.DYNAMIC;
                }
            }

            if (field.value().isPresent()) {
                Type valueType = visit(field.value().get());

                if (!TypeHooks.isSubtypeOf(valueType, fieldType)) {
                    throw new AnalyzeException("intializer type mismatch", field);
                }
            }

            scope.declare(field.name(), fieldType);
        }

        for (Ast.Stmt.Def method : ast.methods()) {
            List<Type> parameterTypes = new ArrayList<>();

            for (Optional<String> parameterType : method.parameterTypes()) {
                if (parameterType.isPresent()) {
                    String name = parameterType.get();
                    Type parameterResolvedType = resolveNamedType(name, method);
                    parameterTypes.add(parameterResolvedType);
                }
                else {
                    parameterTypes.add(Type.DYNAMIC);
                }
            }

            Type returnType;
            if (method.returnType().isPresent()) {
                String name = method.returnType().get();
                returnType = resolveNamedType(name, method);
            } else {
                returnType = Type.DYNAMIC;
            }

            Type.Function methodType = new Type.Function(parameterTypes, returnType);
            scope.declare(method.name(), methodType);
        }

        return type;
    }

    public static final class ContextHooks {
        public static Set<String> mergeUninitialized(List<Set<String>> children) {
            if (children.isEmpty()) {
                return new HashSet<>();
            }

            Set<String> merged = new HashSet<>(children.get(0));

            for (int i = 1; i < children.size(); i++) {
                merged.retainAll(children.get(i));
            }

            return merged;
        }

        public static boolean mergeReturns(List<Boolean> children) {
            if (children.isEmpty()) {
                return false;
            }

            for (boolean child : children) {
                if (!child) {
                    return false;
                }
            }
            return true;
        }

    }

    public static final class EnvironmentHooks {
        public static final Type SQRT = new Type.Function(
                List.of(Type.DECIMAL),
                Type.DECIMAL
        );

        public static final Type RANGE = new Type.Function(
                List.of(Type.INTEGER, Type.INTEGER),
                Type.ITERABLE
        );

    }

    public static final class TypeHooks {
        public static boolean isSubtypeOf(Type subtype, Type supertype) {
            if (subtype.equals(supertype)) {
                return true;
            }
            else if (supertype.equals(Type.ANY)) {
                return true;
            }
            else if (subtype.equals(Type.DYNAMIC) || supertype.equals(Type.DYNAMIC)) {
                return true;
            }
            else if (supertype.equals(Type.EQUATABLE)) {
                if (subtype.equals(Type.NIL)) {
                    return true;
                } else if (subtype.equals(Type.BOOLEAN)) {
                    return true;
                } else if (subtype.equals(Type.INTEGER)) {
                    return true;
                } else if (subtype.equals(Type.DECIMAL)) {
                    return true;
                } else if (subtype.equals(Type.CHARACTER)) {
                    return true;
                } else if (subtype.equals(Type.STRING)) {
                    return true;
                } else if (subtype.equals(Type.COMPARABLE)) {
                    return true;
                } else if (subtype.equals(Type.ITERABLE)) {
                    return true;
                } else if (subtype instanceof Type.ObjectType) {
                    return true;
                } else {
                    return false;
                }
            }
            else if (supertype.equals(Type.COMPARABLE)) {
                if (subtype.equals(Type.BOOLEAN)) {
                    return true;
                } else if (subtype.equals(Type.INTEGER)) {
                    return true;
                } else if (subtype.equals(Type.DECIMAL)) {
                    return true;
                } else if (subtype.equals(Type.CHARACTER)) {
                    return true;
                } else if (subtype.equals(Type.STRING)) {
                    return true;
                } else {
                    return false;
                }
            }
            else if (subtype instanceof Type.ObjectType objectType) {
                Optional<Type> prototype = objectType.scope().get("prototype");

                if (prototype.isPresent()) {
                    return isSubtypeOf(prototype.get(), supertype);
                } else {
                    return false;
                }
            }
            else {
                return false;
            }
        }

    }

    private Type resolveRequired(String name, Ast ast) throws AnalyzeException {
        Optional<Type> type = context.scope().resolve(name);

        if (type.isPresent()) {
            return type.get();
        } else {
            throw new AnalyzeException("name" + name, ast);
        }
    }

    private Type resolveNamedType(String name, Ast ast) throws AnalyzeException {
        Type type = Environment.TYPES.get(name);

        if (type != null) {
            return type;
        }

        Optional<Type> resolved = context.scope().resolve(name);

        if (resolved.isEmpty()) {
            throw new AnalyzeException("type " + name, ast);
        }

        Type finalType = resolved.get();

        if (finalType instanceof Type.ObjectType) {
            return finalType;
        } else {
            throw new AnalyzeException("not an object type " + name, ast);
        }
    }

    private Type resolveProperty(Type.ObjectType type, String name, Ast ast) throws AnalyzeException {
        Type current = type;

        while (current instanceof Type.ObjectType objectType) {
            Optional<Type> resolved = objectType.scope().get(name);

            if (resolved.isPresent()) {
                return resolved.get();
            }

            Optional<Type> prototype = objectType.scope().get("prototype");

            if (prototype.isPresent()) {
                current = prototype.get();
            } else {
                break;
            }
        }
        throw new AnalyzeException("property " + name, ast);
    }

}