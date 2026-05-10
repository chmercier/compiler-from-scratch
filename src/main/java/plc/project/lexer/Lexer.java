package plc.project.lexer;

import java.util.ArrayList;
import java.util.List;

/**
 * The lexer works through a combination of {@link #lex()}, which repeatedly
 * calls {@link #lexToken()} and skips over whitespace/comments, and
 * {@link #lexToken()}, which determines the type of the next token and
 * delegates to the corresponding lex method.
 *
 * <p>Additionally, {@link CharStream} manages the lexer state and contains
 * {@link CharStream#peek} and {@link CharStream#match}. These are helpful
 * utilities for working with character state and building tokens.
 */
public final class Lexer {

    private final CharStream chars;

    public Lexer(String input) {
        chars = new CharStream(input);
    }

    public List<Token> lex() throws LexException {
        var tokens = new ArrayList<Token>();

        while (chars.has(0)) {

            // Skip whitespace/comments (skipped ::= whitespace | comment)
            // NOTE: Use \u0008 for backspace, NOT \b (regex word-boundary).
            if (chars.peek("[ \\u0008\\n\\r\\t]")) {
                lexWhitespace();
                continue;
            }
            if (chars.peek("/", "/")) {
                lexComment();
                continue;
            }
            // Emit tokens
            tokens.add(lexToken());
        }
        return tokens;
    }

    private void lexWhitespace(){
        //[ \b\n\r\t]+
        // Use \u0008 for backspace, not the \b !!
        while (chars.has(0) && chars.peek("[ \\u0008\\n\\r\\t]")) {
            chars.match("[ \\u0008\\n\\r\\t]");
        }
        chars.emit(); // discard
    }

    private void lexComment(){
        // '/' '/' [^\n\r]*
        chars.match("/", "/");
        while (chars.has(0) && !chars.peek("[\\n\\r]")) {
            chars.match(".");
        }
        chars.emit(); // discard
    }

    private Token lexToken() throws LexException {
        // identifier | number | character | string | operator

        if (chars.peek("[A-Za-z_]")) {
            return lexIdentifier();
        }

        // number can start with digit OR with sign followed by digit
        if (chars.peek("[0-9]") || (chars.peek("[+-]") && chars.has(1) && chars.peek("[+-]", "[0-9]"))) {
            return lexNumber();
        }

        if (chars.peek("'")) {
            return lexCharacter();
        }

        if (chars.peek("\"")) {
            return lexString();
        }

        return lexOperator();
    }

    private Token lexIdentifier() {
        //= [A-Za-z_] [A-Za-z0-9_-]*
        chars.match("[A-Za-z_]");
        while (chars.has(0) && chars.peek("[A-Za-z0-9_-]")) {
            chars.match("[A-Za-z0-9_-]");
        }
        return new Token(Token.Type.IDENTIFIER, chars.emit());
    }

    private Token lexNumber() throws LexException {
        // [+-]? [0-9]+ ('.' [0-9]+)? ('e' [+-]? [0-9]+)?
        //'.' and 'e'....

        if (chars.peek("[+-]")) {
            chars.match("[+-]");
        }

        if (!chars.has(0) || !chars.peek("[0-9]")) {
            throw new LexException("needs digit!!", chars.index);
        }

        while (chars.has(0) && chars.peek("[0-9]")) {
            chars.match("[0-9]");
        }

        boolean decimal = false;

        // decimal part only if '.' followed by digit (maximal munch but no commit)
        if (chars.has(1) && chars.peek("\\.", "[0-9]")) {
            decimal = true;
            chars.match("\\.");
            while (chars.has(0) && chars.peek("[0-9]")) {
                chars.match("[0-9]");
            }
        }

        // exponent part only if 'e' followed by digit OR sign+digit (no commit)
        if (chars.has(1) && chars.peek("e", "[0-9]")) {
            chars.match("e");
            while (chars.has(0) && chars.peek("[0-9]")) {
                chars.match("[0-9]");
            }
        } else if (chars.has(2) && chars.peek("e", "[+-]", "[0-9]")) {
            chars.match("e");
            chars.match("[+-]");
            while (chars.has(0) && chars.peek("[0-9]")) {
                chars.match("[0-9]");
            }
        }

        return new Token(decimal ? Token.Type.DECIMAL : Token.Type.INTEGER, chars.emit());
    }

    private Token lexCharacter() throws LexException {
        // character ::= ['] ([^'\n\r\\] | escape) [']
        // commits on opening '

        chars.match("'");

        // must have 1 char/escape, then closing '
        if (!chars.has(0)) {
            throw new LexException("kill char", chars.index);
        }

        if (chars.peek("\\\\")) {
            lexEscape(); // consumes \x
        } else {
            // regular char cannot be ', newline, carriage return, or backslash
            if (chars.peek("['\\n\\r\\\\]")) {
                throw new LexException("char not valid", chars.index);
            }
            chars.match(".");
        }

        // must end immediately with '
        if (!chars.has(0) || !chars.peek("'")) {
            throw new LexException("char literal too long", chars.index);
        }

        chars.match("'");

        return new Token(Token.Type.CHARACTER, chars.emit());
    }

    private Token lexString() throws LexException {
        //'"' ([^"\n\r\\] | escape)* '"'
        chars.match("\"");

        while (chars.has(0) && !chars.peek("\"")) {

            if (chars.peek("[\\n\\r]")) {
                throw new LexException("kill string literal", chars.index);
            }

            if (chars.peek("\\\\")) {
                lexEscape();
            } else {
                // any char except ", newline, carriage return, or backslash
                if (chars.peek("[\"\\n\\r\\\\]")) {
                    // only '"' ends the loop; newline handled above; '\' handled above
                    throw new LexException("char not valid", chars.index);
                }
                chars.match(".");
            }
        }

        if (!chars.has(0) || !chars.peek("\"")) {
            throw new LexException("kill string literal", chars.index);
        }

        chars.match("\"");
        return new Token(Token.Type.STRING, chars.emit());
    }

    private void lexEscape() throws LexException {
        //  '\' [bnrt'"\]
        //called  when  char is '\'

        if (!chars.match("\\\\")){
            throw new LexException("escape backslash", chars.index);
        }

        if (!chars.has(0)) {
            throw new LexException("not killed escape sequence", chars.index);
        }

        if (!chars.peek("[bnrt'\"\\\\]")) {
            throw new LexException("not valid escape sequence", chars.index);
        }

        chars.match("[bnrt'\"\\\\]");
    }

    public Token lexOperator() throws LexException {
        // [<>!=] '='? | [^A-Za-z_0-9'" \b\n\r\t]
        // NOt \b :(

        if (chars.peek("[<>!=]")) {
            chars.match("[<>!=]");
            if (chars.has(0) && chars.peek("=")) {
                chars.match("=");
            }
            return new Token(Token.Type.OPERATOR, chars.emit());
        }

        if (chars.peek("[^A-Za-z_0-9'\" \\u0008\\n\\r\\t]")) {
            chars.match("[^A-Za-z_0-9'\" \\u0008\\n\\r\\t]");
            return new Token(Token.Type.OPERATOR, chars.emit());
        }

        throw new LexException("wrong char", chars.index);
    }

    /**
     * A helper class for maintaining the state of the character stream (input)
     * and methods for building up token literals.
     */
    private static final class CharStream {

        private final String input;
        private int index = 0;
        private int length = 0;

        public CharStream(String input) {
            this.input = input;
        }

        public boolean has(int offset) {
            return index + offset < input.length();
        }
        /**
         * Returns true if the next character(s) match their corresponding
         * pattern(s). Each pattern is a regex matching ONE character, e.g.:
         *  - peek("/") is valid and will match the next character
         *  - peek("/", "/") is valid and will match the next two characters
         *  - peek("/+") is conceptually invalid, but will match one character
         *  - peek("//") is strictly invalid as it can never match one character
         */
        public boolean peek(String... patterns) {
            if (!has(patterns.length - 1)) {
                return false;
            }
            for (int offset = 0; offset < patterns.length; offset++) {
                var character = input.charAt(index + offset);
                if (!String.valueOf(character).matches(patterns[offset])) {
                    return false;
                }
            }
            return true;
        }
        /**
         * Equivalent to peek, but also advances the character stream.
         */

        public boolean match(String... patterns) {
            var peek = peek(patterns);
            if (peek) {
                index += patterns.length;
                length += patterns.length;
            }
            return peek;
        }
        /**
         * Returns the literal built by all characters matched since the last
         * call to emit(); also resetting the length for subsequent tokens.
         */
        public String emit() {
            var literal = input.substring(index - length, index);
            length = 0;
            return literal;
        }

    }

}
