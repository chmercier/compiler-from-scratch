package plc.project.parser;

import com.google.common.base.Preconditions;
import plc.project.lexer.Token;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * This style of parser is called <em>recursive descent</em>. Each rule in our
 * grammar has dedicated function, and references to other rules correspond to
 * calling that function. Recursive rules are therefore supported by actual
 * recursive calls, while operator precedence is encoded via the grammar.
 *
 * <p>The parser has a similar architecture to the lexer, just with
 * {@link Token}s instead of characters. As before, {@link TokenStream#peek} and
 * {@link TokenStream#match} help with traversing the token stream. Instead of
 * emitting tokens, you will instead need to extract the literal value via
 * {@link TokenStream#get} to be added to the relevant AST.
 */
public final class Parser {

    private final TokenStream tokens;

    public Parser(List<Token> tokens) {
        this.tokens = new TokenStream(tokens);
    }

    public Ast parse(String rule) throws ParseException {
        var ast = switch (rule) {
            case "source" -> parseSource();
            case "stmt" -> parseStmt();
            case "expr" -> parseExpr();
            default -> throw new AssertionError(rule);
        };
        if (tokens.has(0)) {
            throw new ParseException("Expected end of input.", tokens.getNext());
        }
        return ast;
    }

    private Ast.Source parseSource() throws ParseException {
        var statements = new ArrayList<Ast.Stmt>();
        while (tokens.has(0)) {
            statements.add(parseStmt());
        }
        return new Ast.Source(statements);
    }

    private Ast.Stmt parseStmt() throws ParseException {
        if (tokens.peek("LET")) return parseLetStmt();
        if (tokens.peek("DEF")) return parseDefStmt();
        if (tokens.peek("IF")) return parseIfStmt();
        if (tokens.peek("FOR")) return parseForStmt();
        if (tokens.peek("RETURN")) return parseReturnStmt();
        return parseExpressionOrAssignmentStmt();
    }

    private Ast.Stmt parseLetStmt() throws ParseException {
        if (!tokens.match("LET")) {
            throw new ParseException("needs LET", tokens.getNext());
        }
        if (!tokens.match(Token.Type.IDENTIFIER)) {
            throw new ParseException("needs identifier", tokens.getNext());
        }

        String name = tokens.get(-1).literal();
        Optional<String> type = Optional.empty();
        Optional<Ast.Expr> value = Optional.empty();

        if (tokens.match(":")) {
            if (!tokens.match(Token.Type.IDENTIFIER)) {
                throw new ParseException("needs type name", tokens.getNext());
            }
            type = Optional.of(tokens.get(-1).literal());
        }

        if (tokens.match("=")) {
            value = Optional.of(parseExpr());
        }

        if (!tokens.match(";")) {
            throw new ParseException("needs \";\"", tokens.getNext());
        }

        return new Ast.Stmt.Let(name, type, value);
    }

    private Ast.Stmt parseDefStmt() throws ParseException {
        if (!tokens.match("DEF")) {
            throw new ParseException("needs DEF", tokens.getNext());
        }
        if (!tokens.match(Token.Type.IDENTIFIER)) {
            throw new ParseException("needs identifier", tokens.getNext());
        }

        String name = tokens.get(-1).literal();

        if (!tokens.match("(")) {
            throw new ParseException("Needs '('", tokens.getNext());
        }

        List<String> parameters = new ArrayList<>();
        List<Optional<String>> parameterTypes = new ArrayList<>();

        if (!tokens.peek(")")) {
            if (!tokens.match(Token.Type.IDENTIFIER)) {
                throw new ParseException("needs param", tokens.getNext());
            }

            parameters.add(tokens.get(-1).literal());

            if (tokens.match(":")) {
                if (!tokens.match(Token.Type.IDENTIFIER)) {
                    throw new ParseException("needs parameter type", tokens.getNext());
                }
                parameterTypes.add(Optional.of(tokens.get(-1).literal()));
            } else {
                parameterTypes.add(Optional.empty());
            }

            while (tokens.match(",")) {
                if (!tokens.match(Token.Type.IDENTIFIER)) {
                    throw new ParseException("needs param", tokens.getNext());
                }

                parameters.add(tokens.get(-1).literal());

                if (tokens.match(":")) {
                    if (!tokens.match(Token.Type.IDENTIFIER)) {
                        throw new ParseException("needs parameter type", tokens.getNext());
                    }
                    parameterTypes.add(Optional.of(tokens.get(-1).literal()));
                } else {
                    parameterTypes.add(Optional.empty());
                }
            }
        }

        if (!tokens.match(")")) {
            throw new ParseException("needs ')'", tokens.getNext());
        }

        Optional<String> returnType = Optional.empty();
        if (tokens.match(":")) {
            if (!tokens.match(Token.Type.IDENTIFIER)) {
                throw new ParseException("needs return type", tokens.getNext());
            }
            returnType = Optional.of(tokens.get(-1).literal());
        }

        if (!tokens.match("DO")) {
            throw new ParseException("needs DO", tokens.getNext());
        }

        List<Ast.Stmt> body = new ArrayList<>();
        while (!tokens.peek("END")) {
            if (!tokens.has(0)) {
                throw new ParseException("Needs END", tokens.getNext());
            }
            body.add(parseStmt());
        }

        if (!tokens.match("END")) {
            throw new ParseException("Needs END", tokens.getNext());
        }

        return new Ast.Stmt.Def(name, parameters, parameterTypes, returnType, body);
    }

    private Ast.Stmt parseIfStmt() throws ParseException {
        if (!tokens.match("IF")) {
            throw new ParseException("needs if", tokens.getNext());
        }
        Ast.Expr conditionExpression = parseExpr();

        // needs DO
        if (!tokens.match("DO")) {
            throw new ParseException("Expected 'DO' after IF condition.", tokens.getNext());
        }
        List<Ast.Stmt> thenBranchStatements = new ArrayList<>();

        while (true) {
            if (tokens.peek("ELSE")) {
                // stop then-branch (we will parse else branch next)
                break;
            }
            else if (tokens.peek("END")) {
                // stop then-branch (no else branch)
                break;
            }
            else if (!tokens.has(0)) {
                // ran out of tokens before END
                throw new ParseException("Expected 'END' to close IF.", tokens.getNext());
            }
            else {
                thenBranchStatements.add(parseStmt());
            }
        }
        List<Ast.Stmt> elseBranchStatements = new ArrayList<>();
        if (tokens.match("ELSE")){
            while (true){
                if (tokens.peek("END")){
                    // stop else-branch
                    break;
                }
                else if (!tokens.has(0)) {
                    // ran out of tokens before END
                    throw new ParseException("Needs END", tokens.getNext());
                }
                else {
                    elseBranchStatements.add(parseStmt());
                }
            }
        }
//        else {
//
//        }
        if (!tokens.match("END")){ //Must end in END
            throw new ParseException("Needs END", tokens.getNext());
        }

        return new Ast.Stmt.If(conditionExpression, thenBranchStatements, elseBranchStatements);
    }

    private Ast.Stmt parseForStmt() throws ParseException {
        if (!tokens.match("FOR")) {
            throw new ParseException("needs FOR", tokens.getNext());
        }
        if (!tokens.match(Token.Type.IDENTIFIER)) {
            throw new ParseException("identifier for FOR", tokens.getNext());
        }
        String name = tokens.get(-1).literal();

        if (!tokens.match("IN")) {
            throw new ParseException("needs In", tokens.getNext());
        }
        Ast.Expr iterable = parseExpr();
        if (!tokens.match("DO")) {
            throw new ParseException("needs do", tokens.getNext());
        }
        List<Ast.Stmt> body = new ArrayList<>();
        while (!tokens.peek("END")) {
            if (!tokens.has(0)) {
                throw new ParseException("needs END at ending", tokens.getNext());
            }
            body.add(parseStmt());
        }
        if (!tokens.match("END")) {
            throw new ParseException("needs END", tokens.getNext());
        }
        return new Ast.Stmt.For(name, iterable, body);
    }

    private Ast.Stmt parseReturnStmt() throws ParseException {
        // begin with lteral return
        if (!tokens.match("RETURN")) {
            throw new ParseException("needs RETURN", tokens.getNext());
        }
        Ast.Expr returnValueExpression = null;
        if (tokens.peek(";")){
            returnValueExpression = null;
        }
        else if (tokens.peek("IF")){
            returnValueExpression = null;
        }
        else{
            returnValueExpression = parseExpr();
        }

        Ast.Expr returnConditionExpression = null;
        if (tokens.match("IF")) {
            returnConditionExpression = parseExpr();
        }
        else {
            returnConditionExpression = null;
        }

        // Need ;
        if (!tokens.match(";")) {
            throw new ParseException("needs \";\"", tokens.getNext());
        }
        //syntactial sugar
        if (returnConditionExpression != null) {

            Ast.Stmt.Return returnStatement = new Ast.Stmt.Return(Optional.ofNullable(returnValueExpression));
            List<Ast.Stmt> thenStatements = List.of(returnStatement);
            List<Ast.Stmt> elseStatements = List.of();
            return new Ast.Stmt.If(returnConditionExpression, thenStatements, elseStatements);
        }
        else {
            // normal RETURN
            return new Ast.Stmt.Return(Optional.ofNullable(returnValueExpression));
        }
    }

    private Ast.Stmt parseExpressionOrAssignmentStmt() throws ParseException {
        // if = parse second bs assignment
        Ast.Expr targetExpression = parseExpr(); //still parse left

        if (tokens.match("=")) {
            Ast.Expr assignedValueExpression = parseExpr();

            if (!tokens.match(";")) {
                throw new ParseException("needs ;", tokens.getNext());
            }
            else{
                return new Ast.Stmt.Assignment(targetExpression, assignedValueExpression);
            } //consume

        }
        else{
            if (!tokens.match(";")) {
                throw new ParseException("needs ;", tokens.getNext());
            }
            else{
                return new Ast.Stmt.Expression(targetExpression);
            }
        }
    }

    private Ast.Expr parseExpr() throws ParseException {
        //dont actually take in expression
        return parseLogicalExpr();
    }

    private Ast.Expr parseLogicalExpr() throws ParseException {
        Ast.Expr leftExpression = parseComparisonExpr();
        while (tokens.peek("AND") || tokens.peek("OR")) {

            // Explicitly consume AND/OR. (Avoid matching by “whatever the current literal is”.)
            String operatorText;
            if (tokens.match("AND")) {
                operatorText = "AND";
            }
            else if (tokens.match("OR")) {
                operatorText = "OR";
            }
            else {
                throw new ParseException("Expected AND or OR.", tokens.getNext());
            }

            Ast.Expr rightExpression = parseComparisonExpr();
            leftExpression = new Ast.Expr.Binary(operatorText, leftExpression, rightExpression);
        }

        return leftExpression;
    }

    private Ast.Expr parseComparisonExpr() throws ParseException {
        Ast.Expr leftExpression = parseAdditiveExpr();

        while (true) {
            String operatorText = null;
            // order matters!
            if (tokens.match("<=")) operatorText = "<=";
            else if (tokens.match("<")) operatorText = "<";
            else if (tokens.match(">=")) operatorText = ">=";
            else if (tokens.match(">")) operatorText = ">";
            else if (tokens.match("==")) operatorText = "==";
            else if (tokens.match("!=")) operatorText = "!=";

            if (operatorText == null) {
                // No operator
                break;
            }
            Ast.Expr rightExpression = parseAdditiveExpr();
            leftExpression = new Ast.Expr.Binary(operatorText, leftExpression, rightExpression);
        }

        return leftExpression;
    }

    private Ast.Expr parseAdditiveExpr() throws ParseException {
        Ast.Expr leftExpression = parseMultiplicativeExpr();

        while (true) {
            String operatorText = null;

            if (tokens.match("+")) operatorText = "+";
            else if (tokens.match("-")) operatorText = "-";

            if (operatorText == null) {
                // no operator
                break;
            }
            Ast.Expr rightExpression = parseMultiplicativeExpr();
            leftExpression = new Ast.Expr.Binary(operatorText, leftExpression, rightExpression);
        }
        return leftExpression;
    }

    private Ast.Expr parseMultiplicativeExpr() throws ParseException {
        Ast.Expr leftExpression = parseSecondaryExpr();

        while (true) {
            String operatorText = null;
            if (tokens.match("*")) operatorText = "*";
            else if (tokens.match("/")) operatorText = "/";

            if (operatorText == null) {
                // no multiplation or division
                break;
            }

            Ast.Expr rightExpression = parseSecondaryExpr();
            leftExpression = new Ast.Expr.Binary(operatorText, leftExpression, rightExpression);
        }
        return leftExpression;
    }
    private Ast.Expr parseSecondaryExpr() throws ParseException {
        Ast.Expr receiverExpression = parsePrimaryExpr();
        while (tokens.match(".")) {

            // need have an identifier.
            if (!tokens.match(Token.Type.IDENTIFIER)) {
                throw new ParseException("identifier when '.'.", tokens.getNext());
            }
            String memberName = tokens.get(-1).literal();

            if (tokens.match("(")) {
                List<Ast.Expr> argumentExpressions = new ArrayList<>();

                // may be 0 arguments?
                if (!tokens.peek(")")) {
                    argumentExpressions.add(parseExpr());

                    // cs
                    while (tokens.match(",")) {
                        argumentExpressions.add(parseExpr());
                    }
                }

                //stop argument list
                if (!tokens.match(")")) {
                    throw new ParseException("')'", tokens.getNext());
                }
                receiverExpression = new Ast.Expr.Method(receiverExpression, memberName, argumentExpressions);
            }
            else {
                receiverExpression = new Ast.Expr.Property(receiverExpression, memberName);
            }
        }
        return receiverExpression;
    }
    // :(
    private Ast.Expr parsePrimaryExpr() throws ParseException{
        // Big if else :|
        Ast.Expr expression;

        // LITERALS
        if (tokens.match("NIL")){
            expression = new Ast.Expr.Literal(null);
        }
        else if (tokens.match("TRUE")){
            expression = new Ast.Expr.Literal(true);
        }
        else if (tokens.match("FALSE")){
            expression = new Ast.Expr.Literal(false);
        }
        else if (tokens.match(Token.Type.INTEGER)) {
            String integerText = tokens.get(-1).literal(); //What you just took in
            try{
                expression = new Ast.Expr.Literal(new BigInteger(integerText));
            }
            catch (NumberFormatException e) {
                throw new ParseException("invalid int", tokens.getNext());
            }
        }
        else if (tokens.match(Token.Type.DECIMAL)) {
            String decimalText = tokens.get(-1).literal();
            try {
                expression = new Ast.Expr.Literal(new BigDecimal(decimalText));
            }
            catch (NumberFormatException e) {
                throw new ParseException("invalid float", tokens.getNext());
            }
        }
        else if (tokens.match(Token.Type.CHARACTER)) {
            String characterRaw = tokens.get(-1).literal(); //WHAT YOU TAKE IN
            // Cuts out ''
            String characterInner = characterRaw.substring(1, characterRaw.length() - 1);

            char characterValue;
            if (characterInner.length() == 1){ //checks if just a vs /a
                characterValue = characterInner.charAt(0);
            }

            else if (characterInner.length() == 2 && characterInner.charAt(0) == '\\') {
                char escapeCode = characterInner.charAt(1);
                if (escapeCode == 'n') characterValue = '\n';
                else if (escapeCode == 't') characterValue = '\t';
                else if (escapeCode == 'r') characterValue = '\r';
                else if (escapeCode == 'b') characterValue = '\b';
                else if (escapeCode == 'f') characterValue = '\f';
                else if (escapeCode == '\'') characterValue = '\'';
                else if (escapeCode == '"') characterValue = '"';
                else if (escapeCode == '\\') characterValue = '\\';
                else throw new ParseException("escape char", tokens.getNext());
            }
            else{
                throw new ParseException("invalid char", tokens.getNext());
            }
            expression = new Ast.Expr.Literal(characterValue);
        }
        else if (tokens.match(Token.Type.STRING)) {
            String stringRaw = tokens.get(-1).literal(); //Strips quotes
            String stringInner = stringRaw.substring(1, stringRaw.length() - 1);
            StringBuilder stringValue = new StringBuilder();

            for (int index = 0; index < stringInner.length(); index++){

                char currentChar = stringInner.charAt(index);
                if (currentChar != '\\') {
                    stringValue.append(currentChar);
                }
                else{
                    if (index + 1 >= stringInner.length()) {
                        throw new ParseException("Invalid escape.", tokens.getNext());
                    }

                    char escapeCode = stringInner.charAt(index + 1);
                    index++; // consume escape code

                    if (escapeCode == 'n') stringValue.append('\n');
                    else if (escapeCode == 't') stringValue.append('\t');
                    else if (escapeCode == 'r') stringValue.append('\r');
                    else if (escapeCode == 'b') stringValue.append('\b');
                    else if (escapeCode == 'f') stringValue.append('\f');
                    else if (escapeCode == '"') stringValue.append('"');
                    else if (escapeCode == '\'') stringValue.append('\'');
                    else if (escapeCode == '\\') stringValue.append('\\');
                    else throw new ParseException("escape", tokens.getNext()); //same as char
                }
            }

            expression = new Ast.Expr.Literal(stringValue.toString());
        }

        // GROUP
        else if (tokens.peek("(")) { //verify if group
            expression = parseGroupExpr();
        }
        else if (tokens.match("OBJECT")) { //If it is an object parse
            Optional<String> objectName = Optional.empty();

            if (tokens.peek(Token.Type.IDENTIFIER) && !tokens.peek("DO")) {
                tokens.match(Token.Type.IDENTIFIER);
                objectName = Optional.of(tokens.get(-1).literal());
            }

            if (!tokens.match("DO")) {
                throw new ParseException("needs \"DO\"", tokens.getNext());
            }

            List<Ast.Stmt.Let> objectFields = new ArrayList<>();
            while (tokens.peek("LET")) {
                Ast.Stmt fieldStmt = parseLetStmt();
                objectFields.add((Ast.Stmt.Let) fieldStmt);
            }

            List<Ast.Stmt.Def> objectMethods = new ArrayList<>();
            while (tokens.peek("DEF")) {
                Ast.Stmt methodStmt = parseDefStmt();
                objectMethods.add((Ast.Stmt.Def) methodStmt);
            }

            if (!tokens.match("END")){  //Requires END
                throw new ParseException("needs \"END\"", tokens.getNext());
            }
            expression = new Ast.Expr.ObjectExpr(objectName, objectFields, objectMethods);
        }

        // Functions?
        else if(tokens.peek(Token.Type.IDENTIFIER)){
            expression = parseVariableOrFunctionExpr();
        }
        else{ //if NOTHING matches
            throw new ParseException("Expected funct", tokens.getNext());
        }
        return expression;
    }

    private Ast.Expr parseVariableOrFunctionExpr() throws ParseException {
        // variable_or_function_expr

        //must start with identifier
        if (!tokens.match(Token.Type.IDENTIFIER)) {
            throw new ParseException("identifier", tokens.getNext());
        }
        String identifierName = tokens.get(-1).literal();

        //just variable access!
        if (!tokens.match("(")) {
            return new Ast.Expr.Variable(identifierName);
        }

        List<Ast.Expr> argumentExpressions = new ArrayList<>();

        if (!tokens.peek(")")) {
            argumentExpressions.add(parseExpr());
            while (tokens.match(",")) {
                argumentExpressions.add(parseExpr());
            }
        }

        if (!tokens.match(")")) {
            throw new ParseException("')' after function arg", tokens.getNext());
        }

        return new Ast.Expr.Function(identifierName, argumentExpressions);
    }

    private Ast.Expr parseGroupExpr() throws ParseException {
        // group_expr
        if (!tokens.match("(")) {
            throw new ParseException("'('", tokens.getNext());
        }

        // ()  invalid/ expr is required
        if (tokens.peek(")")){
            throw new ParseException("expression inside parentheses", tokens.getNext());
        }

        Ast.Expr groupedExpression = parseExpr();

        if (!tokens.match(")")) {
            throw new ParseException("')'!!!!!!!!!!", tokens.getNext());
        }

        return new Ast.Expr.Group(groupedExpression);
    }

    private static final class TokenStream {

        private final List<Token> tokens;
        private int index = 0;

        private TokenStream(List<Token> tokens) {
            this.tokens = tokens;
        }

        /**
         * Returns true if there is a token at (index + offset).
         */
        public boolean has(int offset) {
            return index + offset < tokens.size();
        }

        /**
         * Returns the token at (index + offset).
         */
        public Token get(int offset) {
            Preconditions.checkState(has(offset));
            return tokens.get(index + offset);
        }

        /**
         * Returns the next token, if present.
         */
        public Optional<Token> getNext() {
            return index < tokens.size() ? Optional.of(tokens.get(index)) : Optional.empty();
        }

        /**
         * Returns true if the next characters match their corresponding
         * pattern. Each pattern is either a {@link Token.Type}, matching tokens
         * of that type, or a {@link String}, matching tokens with that literal.
         * In effect, {@code new Token(Token.Type.IDENTIFIER, "literal")} is
         * matched by both {@code peek(Token.Type.IDENTIFIER)} and
         * {@code peek("literal")}.
         */
        public boolean peek(Object... patterns) {
            if (!has(patterns.length - 1)) {
                return false;
            }
            for (int offset = 0; offset < patterns.length; offset++) {
                var token = tokens.get(index + offset);
                var pattern = patterns[offset];
                Preconditions.checkState(pattern instanceof Token.Type || pattern instanceof String, pattern);
                if (!token.type().equals(pattern) && !token.literal().equals(pattern)) {
                    return false;
                }
            }
            return true;
        }

        /**
         * Equivalent to peek, but also advances the token stream.
         */
        public boolean match(Object... patterns) {
            var peek = peek(patterns);
            if (peek) {
                index += patterns.length;
            }
            return peek;
        }
    }
}
