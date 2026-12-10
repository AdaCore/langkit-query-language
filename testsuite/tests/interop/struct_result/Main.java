import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.utils.LKQLTypesHelper;
import com.adacore.lkql_jit.utils.functions.ReflectionUtils;
import com.adacore.lkql_jit.values.LKQLNull;
import com.adacore.lkql_jit.values.LKQLObject;
import com.adacore.lkql_jit.values.lists.LKQLArrayList;
import java.util.Arrays;

public class Main {
    public static void main(String[] args) {
        try (var context = Liblktlang.AnalysisContext.create()) {
            var unit = context.getUnitFromBuffer(
                "struct Target {}\nstruct Holder { item: Target }", "example.lkt"
            );
            var root = (Liblktlang.LangkitRoot) unit.getRoot();
            var name = root.fDecls().iterator().next().fDecl().fSynName();
            var results = (LKQLArrayList) ReflectionUtils.callProperty(
                name, name.getFieldDescription("p_find_all_references"), null, null,
                new LKQLArrayList(new Object[] { unit })
            );
            System.out.println("References: " + results.size());
            var result = (LKQLObject) results.getContent()[0];
            System.out.println("Fields: " + Arrays.toString(result.keysUncached()));
            var ref = (Liblktlang.RefId) result.getUncached("ref");
            System.out.printf(
                "Reference: %s at %s:%s%n",
                ref.getText(), ref.getUnit().getFileName(false), ref.getSourceLocationRange()
            );

            var positional = (Liblktlang.Argument) context.getUnitFromBuffer(
                "42", "argument.lkt", null, Liblktlang.GrammarRule.ARGUMENT_RULE
            ).getRoot();
            var absent = (LKQLObject) LKQLTypesHelper.toLKQLValue(
                Liblktlang.RefResult.create(positional.fName()), null
            );
            System.out.println(
                "Absent ref is null: " + (absent.getUncached("ref") == LKQLNull.INSTANCE)
            );
        }
    }
}
