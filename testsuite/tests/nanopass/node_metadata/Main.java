import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.langkit_translator.passes.Hierarchy;
import com.adacore.lkql_jit.langkit_translator.passes.PassContext;

public class Main {
    public static void main(String[] args) {
        var library = Liblktlang.getDescription();
        var annotation = PassContext.initial(library).env.get("DeclAnnotation");
        System.out.println("Fields: " + annotation.fields().stream().sorted().toList());

        var hierarchy = Hierarchy.initial(library);
        System.out.println("Is LktNode: " + hierarchy.isInstance("DeclAnnotation", "LktNode"));
        System.out.println("Is Expr: " + hierarchy.isInstance("DeclAnnotation", "Expr"));
    }
}
