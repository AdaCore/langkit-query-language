import com.adacore.liblktlang.Liblktlang;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticLocationProvider;
import java.util.Optional;

public class Main {
    public static void main(String[] args) {
        try (var context = Liblktlang.AnalysisContext.create()) {
            var unit = context.getUnitFromBuffer("  struct A {}\nstruct B {}", "example.lkt");
            DiagnosticLocationProvider provider = node -> Optional.empty();
            var location = provider.primaryLocation(unit.getRoot());
            System.out.printf(
                "%s:%d:%d-%d:%d%n",
                location.source().getName(),
                location.startLine(),
                location.startColumn(),
                location.endLine(),
                location.endColumn()
            );
        }
    }
}
