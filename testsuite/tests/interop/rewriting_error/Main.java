import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.built_ins.BuiltInBody;
import com.adacore.lkql_jit.built_ins.methods.RewritingContextMethodsFactory.RemoveExprFactory;
import com.adacore.lkql_jit.exceptions.LKQLRuntimeError;
import com.oracle.truffle.api.Truffle;
import com.oracle.truffle.api.frame.FrameDescriptor;

public class Main {
    public static void main(String[] args) {
        try (
            var analysis = Liblktlang.AnalysisContext.create();
            var rewriting = analysis.startRewriting()
        ) {
            // A newly created node has no parent to remove it from.
            var node = rewriting.createNode(Liblktlang.NodeKind.ARGUMENT);
            var remove = BuiltInBody.create(RemoveExprFactory.getInstance());
            var frame = Truffle.getRuntime().createVirtualFrame(
                new Object[] { rewriting, node },
                FrameDescriptor.newBuilder().build()
            );
            try {
                remove.executeGeneric(frame);
                throw new AssertionError("Expected remove to fail");
            } catch (LKQLRuntimeError error) {
                System.out.println("Rewrite error: " + error.getMessage());
                var cause = (Liblktlang.LangkitException) error.getCause();
                System.out.println(
                    "Binding message preserved: " + error.getMessage().equals(cause.getMessage())
                );
                System.out.println("Error located at remove: " + (error.getLocation() == remove));
            }
        }
    }
}
