import com.adacore.langkit_support.LangkitSupport;
import com.adacore.lkql_jit.utils.functions.ReflectionUtils;
import com.adacore.lkql_jit.values.lists.LKQLArrayList;

public class Main {
    static class TestUnit extends LangkitSupport.AnalysisUnit {
        @Override
        public LangkitSupport.NodeInterface getRoot() {
            throw new UnsupportedOperationException();
        }

        @Override
        public String getFileName() {
            throw new UnsupportedOperationException();
        }

        @Override
        public String getFileName(boolean fullPath) {
            throw new UnsupportedOperationException();
        }

        @Override
        public int getTokenCount() {
            throw new UnsupportedOperationException();
        }

        @Override
        public int getTriviaCount() {
            throw new UnsupportedOperationException();
        }

        @Override
        public LangkitSupport.TokenInterface getFirstToken() {
            throw new UnsupportedOperationException();
        }

        @Override
        public LangkitSupport.TokenInterface getLastToken() {
            throw new UnsupportedOperationException();
        }

        @Override
        public String getText() {
            throw new UnsupportedOperationException();
        }

        @Override
        public LangkitSupport.AnalysisContextInterface getContext() {
            throw new UnsupportedOperationException();
        }

        @Override
        public LangkitSupport.Diagnostic[] getDiagnostics() {
            throw new UnsupportedOperationException();
        }
    }

    public static void main(String[] args) {
        TestUnit first = new TestUnit();
        TestUnit second = new TestUnit();
        TestUnit[] units = (TestUnit[]) ReflectionUtils.refineArgument(
            new LKQLArrayList(new Object[] {first, second}),
            TestUnit[].class,
            null
        );
        System.out.println("Array has requested type: " + (units.getClass() == TestUnit[].class));
        System.out.println("Array length: " + units.length);
        System.out.println("First unit preserved: " + (units[0] == first));
        System.out.println("Second unit preserved: " + (units[1] == second));
    }
}
