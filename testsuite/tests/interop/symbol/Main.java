import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.nodes.expressions.Expr;
import com.adacore.lkql_jit.utils.functions.ReflectionUtils;

public class Main {
    public static void main(String[] args) {
        try (var context = Liblktlang.AnalysisContext.create()) {
            var unit = context.getUnitFromBuffer("@abstract class Sample {}", "example.lkt");
            var decl = ((Liblktlang.LangkitRoot) unit.getRoot()).fDecls().iterator().next();
            var hasAnnotation = ReflectionUtils.callProperty(
                decl, decl.getFieldDescription("p_has_annotation"), null, new Expr[1], "abstract"
            );
            var node = decl.fDecl();
            var symbol = ReflectionUtils.callProperty(
                node, node.getFieldDescription("p_name"), null, new Expr[0]
            );
            System.out.println("Has abstract annotation: " + hasAnnotation);
            System.out.println("Symbol text: " + (String) symbol);
        }
    }
}
