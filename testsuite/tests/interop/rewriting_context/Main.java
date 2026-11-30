import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.nodes.expressions.value_read.ReadParameter;
import com.oracle.truffle.api.Truffle;
import com.oracle.truffle.api.frame.FrameDescriptor;
import com.oracle.truffle.api.nodes.UnexpectedResultException;

public class Main {
    public static void main(String[] args) throws UnexpectedResultException {
        try (
            var analysis = Liblktlang.AnalysisContext.create();
            var rewriting = analysis.startRewriting()
        ) {
            var frame = Truffle.getRuntime().createVirtualFrame(
                new Object[] { rewriting }, FrameDescriptor.newBuilder().build()
            );
            var parameter = new ReadParameter(null, 0);
            System.out.println(
                "Rewriting context preserved: " + (parameter.executeRewritingContext(frame) == rewriting)
            );
        }
    }
}
