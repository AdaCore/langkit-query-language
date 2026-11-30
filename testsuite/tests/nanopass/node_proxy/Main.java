import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.values.LangkitNodeProxy;

public class Main {
    public static void main(String[] args) {
        try (var context = Liblktlang.AnalysisContext.create()) {
            var unit = context.getUnitFromBuffer(
                "(42)", "example.lkt", null, Liblktlang.GrammarRule.EXPR_RULE
            );
            var root = LangkitNodeProxy.convertAST(unit.getRoot());
            var literal = root.children.get("f_expr");
            System.out.println("Root: " + root.kind);
            System.out.println("Child: " + literal.kind + " " + literal.getField("value"));
        }
    }
}
