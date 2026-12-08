import com.adacore.libadalang.Libadalang;
import com.adacore.lkql_jit.driver.checker.ada.AdaCheckerTraversal;

public class Main {
    public static void main(String[] args) {
        try (var context = Libadalang.AnalysisContext.create()) {
            context.getUnitFromFile("template.ads");
            context.getUnitFromFile("template.adb");
            context.getUnitFromFile("template-helper.adb");
            var root = context.getUnitFromFile("main.adb").getRoot();
            for (boolean follow : new boolean[] { false, true }) {
                System.out.println("Follow instantiations: " + follow);
                var visits = new AdaCheckerTraversal(follow, false).iterator(root);
                boolean stableLookahead = true;
                while (visits.hasNext()) {
                    stableLookahead &= visits.hasNext();
                    var visit = visits.next();
                    if (visit.node() instanceof Libadalang.GotoStmt) {
                        System.out.println(
                            "  " +
                            visit.node().getUnit().getFileName(false) +
                            ": in instantiation=" +
                            visit.inInstantiation()
                        );
                    }
                }
                System.out.println("  Repeated hasNext() stable: " + stableLookahead);
            }

            var visits = new AdaCheckerTraversal(false, true).iterator(root);
            while (visits.hasNext()) {
                var visit = visits.next();
                if (visit.node() instanceof Libadalang.GotoStmt) {
                    System.out.println("SPARK source mode: " + visit.sourceMode());
                }
            }
        }
    }
}
