// Check.java — the bridge to ANTLR for tests/antlr-test.rkt. It decides nothing: for each text of
// the file it is given (the texts stand one after another, a U+0001 between two) it runs the lexer
// and the parser ANTLR generated from the grammar tests/antlr-grammar.rkt makes of HL7's
// mapping.g4 and FHIRPath's fhirpath.g4, and prints one line,
//
//   <n> <offset of the first text no lexer rule matches, or -> <the parser's syntax errors>
//       <where its first one is: the offending token's offset, `end` at the end of the text, or -> <tree> <tokens>
//
// (a tab between two of the six),
//
// the tree (`()` for a text with a syntax error) as lists `(name part …)`: a rule by its name (an alternative with a label by its
// label), a token by the offset it starts at; each token of the text as TYPE:start:stop (offsets
// in characters; a keyword or mark by its own text). The Racket test compares.
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.tree.*;

public class Check {
  static int firstLexError;
  static String firstSyntaxError;

  static void tree(ParseTree t, StringBuilder out) {
    if (t instanceof ParserRuleContext) {
      String name = t.getClass().getSimpleName().replaceFirst("Context$", "");
      out.append('(').append(Character.toLowerCase(name.charAt(0))).append(name.substring(1));
      for (int i = 0; i < t.getChildCount(); i++) tree(t.getChild(i), out);
      out.append(')');
    } else if (t instanceof TerminalNode && !(t instanceof ErrorNode)) {
      Token k = ((TerminalNode) t).getSymbol();
      if (k.getType() != Token.EOF) out.append(' ').append(k.getStartIndex());
    }
  }

  public static void main(String[] args) throws Exception {
    String[] texts = new String(Files.readAllBytes(Paths.get(args[0])), StandardCharsets.UTF_8).split("\u0001", -1);
    StringBuilder out = new StringBuilder();
    for (int n = 0; n < texts.length; n++) {
      firstLexError = -1;
      mappingLexer lexer = new mappingLexer(CharStreams.fromString(texts[n]));
      lexer.removeErrorListeners();
      lexer.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstLexError < 0) firstLexError = ((Lexer) r)._tokenStartCharIndex;
        }
      });
      CommonTokenStream tokens = new CommonTokenStream(lexer);
      mappingParser parser = new mappingParser(tokens);
      parser.removeErrorListeners();
      firstSyntaxError = "-";
      parser.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstSyntaxError.equals("-")) {
            Token k = (Token) symbol;
            firstSyntaxError = k.getType() == Token.EOF ? "end" : Integer.toString(k.getStartIndex());
          }
        }
      });
      ParseTree t = parser.structureMap();
      out.append(n).append('\t').append(firstLexError < 0 ? "-" : Integer.toString(firstLexError)).append('\t')
         .append(parser.getNumberOfSyntaxErrors()).append('\t').append(firstSyntaxError).append('\t');
      if (parser.getNumberOfSyntaxErrors() == 0) tree(t, out); else out.append("()");
      out.append('\t');
      Vocabulary names = lexer.getVocabulary();
      for (Token k : tokens.getTokens()) {
        if (k.getType() == Token.EOF || k.getChannel() != Token.DEFAULT_CHANNEL) continue;
        String name = names.getSymbolicName(k.getType());
        out.append(' ').append(name != null ? name : k.getText()).append(':').append(k.getStartIndex()).append(':').append(k.getStopIndex());
      }
      out.append('\n');
    }
    System.out.print(out);
  }
}
