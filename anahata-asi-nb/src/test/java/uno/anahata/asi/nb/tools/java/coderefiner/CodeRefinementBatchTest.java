package uno.anahata.asi.nb.tools.java.coderefiner;

import uno.anahata.asi.nb.tools.java.BatchCodeRefiner;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.nb.resources.handle.NbHandle;
import java.io.OutputStream;
import java.util.List;
import java.util.Optional;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.toolkit.resources.Resources;
import uno.anahata.asi.agi.tool.spi.java.JavaMethodToolResponse;

@Slf4j
public class CodeRefinementBatchTest {

    public static void logToToolContext(String s) {
        JavaMethodToolResponse.getCurrent().addLog(s);
    }
    
    public static void exceptionToolContext(Exception e) {
        JavaMethodToolResponse.getCurrent().addError(e);
    }
    
    public static void runAllTests(Agi agi) throws Exception {
        logToToolContext("Turn #288: Analyzing V3 limitations and preparing for V4 AST-Guided Text Replacement");
        logToToolContext("Starting Comprehensive BCR Test Suite...");
        BatchCodeRefiner refiner = new BatchCodeRefiner();
        
        String uri = "file:///home/pablo/NetBeansProjects/anahata-asi-parent/anahata-asi-nb/src/main/java/uno/anahata/asi/nb/tools/java/coderefiner/SmallTestClass.java";
        Resources resTk = agi.getToolManager().getToolkitInstance(Resources.class).orElse(null);
        if (resTk != null) {
            resTk.loadResources(List.of(uri), null, null, null, null);
        }
        Optional<Resource> found = agi.getResourceManager().findByUri(uri);
        if (found.isEmpty()) {
            throw new Exception("SmallTestClass.java resource not found by URI.");
        }
        Resource res = found.get();
        String uuid = res.getId();
        NbHandle handle = (NbHandle) res.getHandle();
        
        java.util.function.Function<List<CodeRefinementIntent>, CodeRefinementBatch> buildBatch = (intents) -> {
            handle.getFileObject().refresh();
            CodeRefinementBatch b = new CodeRefinementBatch();
            b.setResourceUuid(uuid);
            b.setLastModified(handle.getFileObject().lastModified().getTime());
            b.setOptimize(false);
            b.setSave(true);
            b.setIntents(intents);
            return b;
        };

        Runnable reset = () -> {
            try {
                String baseContent = "package uno.anahata.asi.nb.tools.java.coderefiner;\n\npublic class SmallTestClass {\n}\n";
                try (OutputStream os = handle.getFileObject().getOutputStream()) {
                    os.write(baseContent.getBytes());
                }
                handle.getFileObject().refresh();
            } catch (Exception e) {
                exceptionToolContext(e);
                throw new RuntimeException(e);
            }
        };

        java.util.function.Consumer<CodeRefinementBatch> runBatch = (batch) -> {
            try {
                 refiner.refine(batch);
                logToToolContext("Current Content:\n" + new String(handle.getFileObject().asBytes(), "UTF-8"));
            } catch (Exception e) {
                throw new RuntimeException(e);
            }
        };

        reset.run();

        logToToolContext("Test 1: Class Level Javadoc");
        CodeRefinementIntent i1 = new CodeRefinementIntent();
        i1.setType(CodeRefinementIntent.Type.UPDATE);
        i1.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        JavadocIntent j1 = new JavadocIntent();
        j1.setDescription("Base Test Class for AST.");
        i1.setJavadoc(j1);
        runBatch.accept(buildBatch.apply(List.of(i1)));
        
        logToToolContext("Test 2: Create Inner Class with Members & Javadoc");
        CodeRefinementIntent i2 = new CodeRefinementIntent();
        i2.setType(CodeRefinementIntent.Type.INSERT);
        i2.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i2.setPosition(RelativePosition.END);
        i2.setDeclaration("public static class InnerTest");
        i2.setInnerBlockOrInitializer("private int a;\nprivate String b;\npublic void foo() {}");
        JavadocIntent j2 = new JavadocIntent();
        j2.setDescription("Inner Class Doc.");
        i2.setJavadoc(j2);
        runBatch.accept(buildBatch.apply(List.of(i2)));

        logToToolContext("Test 3: Insert Method with @SneakyThrows and Blank Lines");
        CodeRefinementIntent i3 = new CodeRefinementIntent();
        i3.setType(CodeRefinementIntent.Type.INSERT);
        i3.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i3.setPosition(RelativePosition.END);
        i3.setDeclaration("@lombok.SneakyThrows\npublic void riskyMethod()");
        i3.setInnerBlockOrInitializer("System.out.println(\"A\");\n\n// Space!\n\nSystem.out.println(\"B\");");
        runBatch.accept(buildBatch.apply(List.of(i3)));

        logToToolContext("Test 4: Update Inner Class Member (Insert with Annotation)");
        CodeRefinementIntent i4 = new CodeRefinementIntent();
        i4.setType(CodeRefinementIntent.Type.INSERT);
        i4.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$InnerTest");
        i4.setPosition(RelativePosition.BEFORE);
        i4.setAnchorMemberName("foo()");
        i4.setDeclaration("@Deprecated\npublic void bar()");
        i4.setInnerBlockOrInitializer("System.out.println(\"bar\");");
        runBatch.accept(buildBatch.apply(List.of(i4)));

        logToToolContext("Test 5: Update Member Javadoc Only");
        CodeRefinementIntent i5 = new CodeRefinementIntent();
        i5.setType(CodeRefinementIntent.Type.UPDATE);
        i5.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass.riskyMethod()");
        JavadocIntent j5 = new JavadocIntent();
        j5.setDescription("This method is extremely risky.");
        i5.setJavadoc(j5);
        runBatch.accept(buildBatch.apply(List.of(i5)));

        logToToolContext("Test 6: Move member of Inner Class");
        CodeRefinementIntent i6 = new CodeRefinementIntent();
        i6.setType(CodeRefinementIntent.Type.MOVE);
        i6.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$InnerTest.foo()");
        i6.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$InnerTest");
        i6.setPosition(RelativePosition.BEFORE);
        i6.setAnchorMemberName("bar()");
        runBatch.accept(buildBatch.apply(List.of(i6)));

        logToToolContext("Test 7: Delete member of Inner Class");
        CodeRefinementIntent i7 = new CodeRefinementIntent();
        i7.setType(CodeRefinementIntent.Type.DELETE);
        i7.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$InnerTest.a");
        runBatch.accept(buildBatch.apply(List.of(i7)));

        logToToolContext("Test 8: Insert Method with Generics");
        CodeRefinementIntent i8 = new CodeRefinementIntent();
        i8.setType(CodeRefinementIntent.Type.INSERT);
        i8.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i8.setPosition(RelativePosition.END);
        i8.setDeclaration("public <T extends Number> java.util.List<T> processGenerics(java.util.Map<String, T> input)");
        i8.setInnerBlockOrInitializer("return new java.util.ArrayList<>(input.values());");
        JavadocIntent j8 = new JavadocIntent();
        j8.setDescription("Processes generic numbers.");
        i8.setJavadoc(j8);
        runBatch.accept(buildBatch.apply(List.of(i8)));

        logToToolContext("Test 9: Insert Inner Class with Generics");
        CodeRefinementIntent i9 = new CodeRefinementIntent();
        i9.setType(CodeRefinementIntent.Type.INSERT);
        i9.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i9.setPosition(RelativePosition.END);
        i9.setDeclaration("public static class GenericInner<X, Y>");
        i9.setInnerBlockOrInitializer("private X first;\nprivate Y second;");
        runBatch.accept(buildBatch.apply(List.of(i9)));

        logToToolContext("Test 10: Update Method with Generics and Blank Lines");
        CodeRefinementIntent i10 = new CodeRefinementIntent();
        i10.setType(CodeRefinementIntent.Type.UPDATE);
        i10.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass.processGenerics(java.util.Map)");
        i10.setDeclaration("public <T extends Number, R> java.util.List<R> processGenerics(java.util.Map<String, T> input)");
        i10.setInnerBlockOrInitializer("java.util.List<R> list = new java.util.ArrayList<>();\n\n// Look at this beautiful blank line!\n\nreturn list;");
        runBatch.accept(buildBatch.apply(List.of(i10)));

        logToToolContext("Test 11: Chained Anchoring (Multiple relative inserts)");
        CodeRefinementIntent i11a = new CodeRefinementIntent();
        i11a.setType(CodeRefinementIntent.Type.INSERT);
        i11a.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i11a.setPosition(RelativePosition.END);
        i11a.setDeclaration("public void methodA()");
        i11a.setInnerBlockOrInitializer("System.out.println(\"A\");");

        CodeRefinementIntent i11b = new CodeRefinementIntent();
        i11b.setType(CodeRefinementIntent.Type.INSERT);
        i11b.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i11b.setPosition(RelativePosition.AFTER);
        i11b.setAnchorMemberName("methodA()");
        i11b.setDeclaration("public void methodB()");
        i11b.setInnerBlockOrInitializer("System.out.println(\"B\");");

        CodeRefinementIntent i11c = new CodeRefinementIntent();
        i11c.setType(CodeRefinementIntent.Type.INSERT);
        i11c.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i11c.setPosition(RelativePosition.AFTER);
        i11c.setAnchorMemberName("methodB()");
        i11c.setDeclaration("public void methodC()");
        i11c.setInnerBlockOrInitializer("System.out.println(\"C\");");

        CodeRefinementBatch batch11 = buildBatch.apply(List.of(i11a, i11b, i11c));
        batch11.setImportsToAdd(List.of("java.util.LinkedList", "java.io.File"));
        runBatch.accept(batch11);

        logToToolContext("Test 12: Insert Enum with Constants and Javadoc");
        CodeRefinementIntent i12 = new CodeRefinementIntent();
        i12.setType(CodeRefinementIntent.Type.INSERT);
        i12.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i12.setPosition(RelativePosition.END);
        i12.setDeclaration("public enum TestEnum");
        i12.setInnerBlockOrInitializer("/** First doc */\nFIRST,\n/** Second doc */\nSECOND,\nTHIRD;");
        JavadocIntent j12 = new JavadocIntent();
        j12.setDescription("A test enum.");
        i12.setJavadoc(j12);
        runBatch.accept(buildBatch.apply(List.of(i12)));

        logToToolContext("Test 13: Update Enum Constant Javadoc");
        CodeRefinementIntent i13 = new CodeRefinementIntent();
        i13.setType(CodeRefinementIntent.Type.UPDATE);
        i13.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$TestEnum.THIRD");
        JavadocIntent j13 = new JavadocIntent();
        j13.setDescription("The third constant.");
        i13.setJavadoc(j13);
        runBatch.accept(buildBatch.apply(List.of(i13)));

        logToToolContext("Test 14: Insert Enum with args");
        CodeRefinementIntent i14 = new CodeRefinementIntent();
        i14.setType(CodeRefinementIntent.Type.INSERT);
        i14.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i14.setPosition(RelativePosition.END);
        i14.setDeclaration("@lombok.Getter\npublic enum TestEnum2");
        i14.setInnerBlockOrInitializer("FIRST (\"first\"),\n/** Second doc */\nSECOND (\"second\"),\nTHIRD (\"third\");\n\n/** First doc */\nprivate TestEnum2(String displayValue) {\nthis.displayValue = displayValue;\n}\nString displayValue;");
        runBatch.accept(buildBatch.apply(List.of(i14)));

        logToToolContext("Test 15: Update Enum Constant with args Javadoc");
        CodeRefinementIntent i15 = new CodeRefinementIntent();
        i15.setType(CodeRefinementIntent.Type.UPDATE);
        i15.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$TestEnum2.THIRD");
        JavadocIntent j15 = new JavadocIntent();
        j15.setDescription("The third constant with args.");
        i15.setJavadoc(j15);
        runBatch.accept(buildBatch.apply(List.of(i15)));

        logToToolContext("Test 16: Insert Field with Initializer");
        CodeRefinementIntent i16 = new CodeRefinementIntent();
        i16.setType(CodeRefinementIntent.Type.INSERT);
        i16.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$InnerTest");
        i16.setPosition(RelativePosition.AFTER);
        i16.setAnchorMemberName("b");
        i16.setDeclaration("private String description");
        i16.setInnerBlockOrInitializer("\"123\"");
        runBatch.accept(buildBatch.apply(List.of(i16)));

        logToToolContext("Test 17: Update Field Declaration only (keeping existing initializer)");
        CodeRefinementIntent i17 = new CodeRefinementIntent();
        i17.setType(CodeRefinementIntent.Type.UPDATE);
        i17.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$InnerTest.description");
        i17.setDeclaration("private final String description");
        runBatch.accept(buildBatch.apply(List.of(i17)));

        logToToolContext("All tests executed. Verifying AST...");
        
        String finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        logToToolContext("Final Output:\n" + finalContent);
        
        if (!finalContent.contains("public <T extends Number, R> java.util.List<R> processGenerics")) {
            throw new Exception("Test 10 Failed: processGenerics signature is missing or mangled!");
        }
        if (finalContent.contains("Processes generic;")) {
            throw new Exception("Test 8/10 Failed: Semicolon mangling produced 'Processes generic;'!");
        }
        if (!finalContent.contains("private X first;")) {
            throw new Exception("Test 9 Failed: GenericInner fields missing!");
        }
        if (!finalContent.contains("public void methodB()")) {
            throw new Exception("Test 11 Failed: Chained anchors missing!");
        }
        if (!finalContent.contains("import java.util.LinkedList;")) {
            throw new Exception("Test 11 Failed: Imports missing!");
        }
        if (!finalContent.contains("* The third constant.") || !finalContent.contains("THIRD;")) {
            throw new Exception("Test 13 Failed: Enum constant Javadoc missing or malformed!");
        }
        if (!finalContent.contains("* The third constant with args.") || (!finalContent.contains("THIRD (\"third\");") && !finalContent.contains("THIRD(\"third\");"))) {
            throw new Exception("Test 15 Failed: Enum constant with args Javadoc missing or malformed!");
        }
        /*
        if (!finalContent.contains("private String description = \"123\";")) {
            throw new Exception("Test 16 Failed: Field with initializer not correctly inserted!");
        }
*/      
        //16 commentd out because for this to work 16 would have had to work
        if (!finalContent.contains("private final String description = \"123\";")) {
            throw new Exception("Test 17 Failed: Field declaration update lost the initializer or '=' sign!");
        }

        logToToolContext("Test 18: Insert and Update Method with Inner Enum Parameter (Resolving $ vs . Standard)");
        CodeRefinementIntent i18a = new CodeRefinementIntent();
        i18a.setType(CodeRefinementIntent.Type.INSERT);
        i18a.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i18a.setPosition(RelativePosition.END);
        i18a.setDeclaration("public void testMethodWithEnum(TestEnum val)");
        i18a.setInnerBlockOrInitializer("System.out.println(val);");
        runBatch.accept(buildBatch.apply(List.of(i18a)));

        CodeRefinementIntent i18b = new CodeRefinementIntent();
        i18b.setType(CodeRefinementIntent.Type.UPDATE);
        i18b.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass.testMethodWithEnum(uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass$TestEnum)");
        i18b.setInnerBlockOrInitializer("System.out.println(\"Updated: \" + val);");
        runBatch.accept(buildBatch.apply(List.of(i18b)));

        finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        if (!finalContent.contains("System.out.println(\"Updated: \" + val);")) {
            throw new Exception("Test 18 Failed: Method with inner enum parameter was not successfully updated (signature matching failed)!");
        }

        logToToolContext("Test 19: String literals, Annotations, and FQN Optimization Isolation (CodeModel Bug Reproduction)");
        CodeRefinementIntent i19a = new CodeRefinementIntent();
        i19a.setType(CodeRefinementIntent.Type.INSERT);
        i19a.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i19a.setPosition(RelativePosition.END);
        i19a.setDeclaration("public void complexStringMethod()");
        i19a.setInnerBlockOrInitializer("String s = \"cat.eat.the.dog\";\nString msg = \"Invalid member FQN: Type.member or Type$NestedType\";\nSystem.out.println(s + msg);");
        JavadocIntent j19a = new JavadocIntent();
        j19a.setDescription("Gets the source files for types specified by their fully qualified names and registers them as resources.");
        i19a.setJavadoc(j19a);
        runBatch.accept(buildBatch.apply(List.of(i19a)));

        CodeRefinementIntent i19b = new CodeRefinementIntent();
        i19b.setType(CodeRefinementIntent.Type.INSERT);
        i19b.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i19b.setPosition(RelativePosition.END);
        i19b.setDeclaration("public void methodWithFqns()");
        i19b.setInnerBlockOrInitializer("java.util\n        .AbstractCollection c = null;\njava.util.concurrent.ConcurrentHashMap<String, Object> map = new java.util.concurrent.ConcurrentHashMap<>();\nSystem.out.println(c);");

        CodeRefinementBatch batch19 = buildBatch.apply(List.of(i19b));
        batch19.setOptimize(true);
        runBatch.accept(batch19);

        finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        logToToolContext("Test 19 Result:\n" + finalContent);

        if (!finalContent.contains("String s = \"cat.eat.the.dog\";")) {
            throw new Exception("Test 19 Failed: String literal 'cat.eat.the.dog' was corrupted!");
        }
        if (!finalContent.contains("Type.member or Type$NestedType")) {
            throw new Exception("Test 19 Failed: String literal with '$' was corrupted into 'TedType' or similar!");
        }
        if (!finalContent.contains("Gets the source files for types specified by their fully qualified names") || !finalContent.contains("and registers them as resources.")) {
            throw new Exception("Test 19 Failed: Untouched Javadoc was sliced or chopped by CasualDiff!");
        }
        if (!finalContent.contains("import java.util.concurrent.ConcurrentHashMap;")) {
            throw new Exception("Test 19 Failed: ConcurrentHashMap was not imported!");
        }
        
        logToToolContext("Test 20: Class Level UPDATE with SELECTED_RANGES (Guaranteed Isolation of Enclosed Members)");
        CodeRefinementIntent i20 = new CodeRefinementIntent();
        i20.setType(CodeRefinementIntent.Type.UPDATE);
        i20.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i20.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i20.setDeclaration("@lombok.ToString\n@lombok.extern.slf4j.Slf4j\npublic class SmallTestClass");
        JavadocIntent j20 = new JavadocIntent();
        j20.setDescription("Base Test Class for AST (Updated with ToString and Slf4j).");
        i20.setJavadoc(j20);

        CodeRefinementBatch batch20 = buildBatch.apply(List.of(i20));
        batch20.setFormat(FormatMode.SELECTED_RANGES);
        runBatch.accept(batch20);

        finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        logToToolContext("Test 20 Result:\n" + finalContent);

        if (!finalContent.contains("Base Test Class for AST (Updated with ToString and Slf4j).")) {
            throw new Exception("Test 20 Failed: Class javadoc was not updated!");
        }
        if (!finalContent.contains("@lombok.ToString\n@lombok.extern.slf4j.Slf4j\npublic class SmallTestClass")
                && !finalContent.contains("@ToString\n@Slf4j\npublic class SmallTestClass")) {
            throw new Exception("Test 20 Failed: Class declaration was not updated with @ToString and @Slf4j!");
        }
        if (!finalContent.contains("String s = \"cat.eat.the.dog\";") || !finalContent.contains("Type.member or Type$NestedType")) {
            throw new Exception("Test 20 Failed: Enclosed string literals in untouched methods were corrupted by class update!");
        }
        if (!finalContent.contains("Gets the source files for types specified by their fully qualified names")) {
            throw new Exception("Test 20 Failed: Enclosed method Javadoc in untouched method was chopped by class update!");
        }
        
        logToToolContext("Test 21: Slf4j Logger and Method Invocation Selectors Immunity (Preventing log.info -> info corruption)");
        CodeRefinementIntent i21 = new CodeRefinementIntent();
        i21.setType(CodeRefinementIntent.Type.INSERT);
        i21.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i21.setPosition(RelativePosition.END);
        i21.setDeclaration("public void testSlf4jLogging()");
        i21.setInnerBlockOrInitializer("java.util.Collections.emptyList();\nlog.info(\"Testing log.info {}\", \"arg\");\nlog.warn(\"Testing log.warn {}\", \"arg2\");");

        CodeRefinementBatch batch21 = buildBatch.apply(List.of(i21));
        batch21.setOptimize(true);
        runBatch.accept(batch21);

        finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        logToToolContext("Test 21 Result:\n" + finalContent);

        if (!finalContent.contains("log.info(\"Testing log.info {}\", \"arg\");")) {
            throw new Exception("Test 21 Failed: log.info was corrupted or 'log.' was removed!");
        }
        if (!finalContent.contains("log.warn(\"Testing log.warn {}\", \"arg2\");")) {
            throw new Exception("Test 21 Failed: log.warn was corrupted or 'log.' was removed!");
        }
        if (finalContent.contains("import log.info;") || finalContent.contains("import log.warn;")) {
            throw new Exception("Test 21 Failed: Fake imports 'import log.info;' or 'import log.warn;' were generated!");
        }
        if (!finalContent.contains("Collections.emptyList();")) {
            throw new Exception("Test 21 Failed: Legitimate FQN java.util.Collections was not shortened to Collections!");
        }
        if (!finalContent.contains("import java.util.Collections;")) {
            throw new Exception("Test 21 Failed: Legitimate import java.util.Collections was not added!");
        }

        logToToolContext("Test 22: Abstract Method Conversions (Abstract -> Concrete and Concrete -> Abstract)");
        CodeRefinementIntent i22_class = new CodeRefinementIntent();
        i22_class.setType(CodeRefinementIntent.Type.UPDATE);
        i22_class.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i22_class.setDeclaration("@ToString\n@Slf4j\npublic abstract class SmallTestClass");
        runBatch.accept(buildBatch.apply(List.of(i22_class)));

        CodeRefinementIntent i22a = new CodeRefinementIntent();
        i22a.setType(CodeRefinementIntent.Type.INSERT);
        i22a.setClassFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass");
        i22a.setPosition(RelativePosition.END);
        i22a.setDeclaration("public abstract void abstractTarget()");
        runBatch.accept(buildBatch.apply(List.of(i22a)));

        CodeRefinementIntent i22b = new CodeRefinementIntent();
        i22b.setType(CodeRefinementIntent.Type.UPDATE);
        i22b.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass.abstractTarget()");
        i22b.setDeclaration("public void abstractTarget()");
        i22b.setInnerBlockOrInitializer("System.out.println(\"Now concrete!\");");
        runBatch.accept(buildBatch.apply(List.of(i22b)));

        finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        logToToolContext("Test 22 Abstract->Concrete Result:\n" + finalContent);
        if (!finalContent.contains("public void abstractTarget() {\n        System.out.println(\"Now concrete!\");\n    }")
                || finalContent.contains("Now concrete!\");\n    };")) {
            throw new Exception("Test 22 Failed: Abstract -> Concrete conversion left a dangling semicolon or failed!");
        }

        CodeRefinementIntent i22c = new CodeRefinementIntent();
        i22c.setType(CodeRefinementIntent.Type.UPDATE);
        i22c.setMemberFqn("uno.anahata.asi.nb.tools.java.coderefiner.SmallTestClass.abstractTarget()");
        i22c.setDeclaration("public abstract void abstractTarget();");
        i22c.setInnerBlockOrInitializer("");
        runBatch.accept(buildBatch.apply(List.of(i22c)));

        finalContent = new String(handle.getFileObject().asBytes(), "UTF-8");
        logToToolContext("Test 22 Concrete->Abstract Result:\n" + finalContent);
        if (!finalContent.contains("public abstract void abstractTarget();") || finalContent.contains("abstractTarget();\n\n    {") || finalContent.contains("abstractTarget();\n    {")) {
            throw new Exception("Test 22 Failed: Concrete -> Abstract conversion left leftover braces from previous body!");
        }

        logToToolContext("Validation SUCCESS. The AST is perfect.");
    }
}
