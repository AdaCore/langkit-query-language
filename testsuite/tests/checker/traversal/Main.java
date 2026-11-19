import com.adacore.langkit_support.LangkitSupport.NodeInterface;
import com.adacore.lkql_jit.driver.checker.CheckerTraversal;
import java.lang.reflect.Proxy;

public class Main {
    private static NodeInterface node(String name, NodeInterface... children) {
        return (NodeInterface) Proxy.newProxyInstance(
            Main.class.getClassLoader(),
            new Class<?>[] { NodeInterface.class },
            (proxy, method, args) -> switch (method.getName()) {
                case "getText" -> name;
                case "isNone" -> name == null;
                case "getChildrenCount" -> children.length;
                case "getChild" -> children[(int) args[0]];
                default -> throw new AssertionError("Unexpected node operation: " + method);
            }
        );
    }

    public static void main(String[] args) {
        var leaf = node("leaf");
        var left = node("left", leaf);
        var right = node("right");
        var none = node(null);
        var root = node("root", left, none, right);
        var traversal = CheckerTraversal.syntaxTree();
        var visits = traversal.iterator(root);
        boolean nodesPreserved = true;
        for (var expected : new NodeInterface[] { root, left, leaf, right }) {
            var visit = visits.next();
            nodesPreserved &= visit.node() == expected;
            System.out.println(
                visit.node().getText() +
                ": in instantiation=" +
                visit.inInstantiation() +
                ", source mode=" +
                visit.sourceMode()
            );
        }
        System.out.println("Node identities and order preserved: " + nodesPreserved);
        System.out.println("Traversal exhausted: " + !visits.hasNext());
        System.out.println("NONE traversal exhausted: " + !traversal.iterator(none).hasNext());

        var chain = leaf;
        for (int i = 1; i < 10_000; i++) {
            chain = node("parent", chain);
        }
        int count = 0;
        for (var it = traversal.iterator(chain); it.hasNext(); ) {
            it.next();
            count++;
        }
        System.out.println("Deep tree nodes visited: " + count);
    }
}
