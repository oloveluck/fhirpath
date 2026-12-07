// Check.java — the bridge to ANTLR for tests/antlr-test.rkt. It decides nothing: it runs the lexer
// and the parser ANTLR generated from HL7's fhirpath.g4 (tests/vendor/fhirpath.g4, as published)
// over each text of a file — the texts one after another, each ended by the character U+001E —
// and prints one line a text:
//
//   <n> <offset of the first text no lexer rule matches, or -> <the parser's syntax errors>
//       <where its first one is: the offending token's offset, `end` at the end of the text, or ->
//       <tree> <a tab> <tokens>
//
// the tree as the parse nests it: (Name child …) for a rule (the name is the alternative's label
// where the grammar gives one: TermExpression, MemberInvocation …), a token as the offset it
// starts at, the end of the text as EOF, what error recovery made up as ERR; each token as
// TYPE:start:stop (offsets in characters, stop the last one's; a token the grammar writes as a
// literal by its own text). The Racket test compares.
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.tree.*;

public class Check {
  static int firstLexError;
  static String firstSyntaxError;

  static void tree(ParseTree t, StringBuilder out) {
    if (t instanceof ErrorNode) {
      out.append(" ERR");
    } else if (t instanceof TerminalNode) {
      Token k = ((TerminalNode) t).getSymbol();
      out.append(' ').append(k.getType() == Token.EOF ? "EOF" : Integer.toString(k.getStartIndex()));
    } else {
      String name = t.getClass().getSimpleName();
      out.append(" (").append(name.endsWith("Context") ? name.substring(0, name.length() - 7) : name);
      for (int i = 0; i < t.getChildCount(); i++) tree(t.getChild(i), out);
      out.append(')');
    }
  }

  public static void main(String[] args) throws Exception {
    String all = new String(Files.readAllBytes(Paths.get(args[0])), StandardCharsets.UTF_8);
    StringBuilder out = new StringBuilder();
    int n = 0;
    int from = 0;
    while (from < all.length()) {
      int to = all.indexOf('\u001e', from);
      String text = all.substring(from, to);
      from = to + 1;
      firstLexError = -1;
      fhirpathLexer lexer = new fhirpathLexer(CharStreams.fromString(text));
      lexer.removeErrorListeners();
      lexer.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstLexError < 0) firstLexError = ((Lexer) r)._tokenStartCharIndex;
        }
      });
      CommonTokenStream tokens = new CommonTokenStream(lexer);
      fhirpathParser parser = new fhirpathParser(tokens);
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
      ParseTree t = parser.entireExpression();
      out.append(n++).append(' ').append(firstLexError < 0 ? "-" : Integer.toString(firstLexError)).append(' ')
         .append(parser.getNumberOfSyntaxErrors()).append(' ').append(firstSyntaxError);
      tree(t, out);
      out.append('\t');
      Vocabulary names = lexer.getVocabulary();
      for (Token k : tokens.getTokens()) {
        if (k.getType() == Token.EOF) continue;
        String name = names.getSymbolicName(k.getType());
        out.append(' ').append(name != null ? name : k.getText()).append(':').append(k.getStartIndex()).append(':').append(k.getStopIndex());
      }
      out.append('\n');
    }
    System.out.print(out);
  }
}
