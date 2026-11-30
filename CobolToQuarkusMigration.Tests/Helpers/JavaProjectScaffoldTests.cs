using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

public sealed class JavaProjectScaffoldTests : IDisposable
{
    private readonly string _run = Path.Join(Path.GetTempPath(), "java-scaffold-" + Guid.NewGuid().ToString("N"));

    public JavaProjectScaffoldTests() => Directory.CreateDirectory(_run);

    public void Dispose()
    {
        if (Directory.Exists(_run)) Directory.Delete(_run, recursive: true);
    }

    private void Write(string relative, string content)
    {
        var path = Path.Join(_run, relative);
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, content);
    }

    [Fact]
    public void OrdinaryConversionWritesCompilerBuildWithoutIntroducingBatchRuntime()
    {
        Write("com/x/A.java", "package com.x; public class A {}");
        JavaProjectScaffold.Write(_run, "com.x").Should().ContainSingle()
            .Which.Should().Be(Path.Join(_run, "pom.xml"));
        var pom = File.ReadAllText(Path.Join(_run, "pom.xml"));
        pom.Should().Contain("<maven.compiler.release>17</maven.compiler.release>")
            .And.Contain("<sourceDirectory>${project.basedir}</sourceDirectory>")
            .And.NotContain("spring-boot")
            .And.NotContain("<mainClass>");
        File.Exists(Path.Join(_run, "application.properties")).Should().BeFalse();
    }

    [Fact]
    public void OrdinaryConversionPreservesExistingBatchBuildAndUserPom()
    {
        JavaProjectScaffold.Write(_run, "com.x", "com.x.jobs.JclBatchApplication");
        var batch = File.ReadAllText(Path.Join(_run, "pom.xml"));
        JavaProjectScaffold.Write(_run, "com.x").Should().BeEmpty();
        File.ReadAllText(Path.Join(_run, "pom.xml")).Should().Be(batch);
        Write("pom.xml", "<project>custom</project>");
        JavaProjectScaffold.Write(_run, "com.x").Should().BeEmpty();
        File.ReadAllText(Path.Join(_run, "pom.xml")).Should().Be("<project>custom</project>");
    }

    [Fact]
    public void DeclaresOnlyTheDependenciesTheCodeImports()
    {
        Write("com/x/A.java", "package com.x;\nimport jakarta.persistence.Entity;\nimport io.quarkus.hibernate.orm.panache.PanacheEntity;\n");
        Write("target/generated-sources/B.java", "import jakarta.ws.rs.GET;\n");

        JavaProjectScaffold.Write(_run, "com.x", "com.x.jobs.JclBatchApplication");

        var pom = File.ReadAllText(Path.Join(_run, "pom.xml"));
        pom.Should().Contain("<artifactId>spring-boot-starter-batch</artifactId>")
            .And.Contain("<artifactId>jakarta.persistence-api</artifactId>")
            .And.Contain("<artifactId>quarkus-hibernate-orm-panache</artifactId>")
            .And.Contain("<mainClass>com.x.jobs.JclBatchApplication</mainClass>")
            .And.Contain("<exclude>target/**</exclude>")
            .And.Contain("<arg>-Xmaxerrs</arg>")
            .And.NotContain("jakarta.ws.rs-api")
            .And.NotContain("jakarta.inject-api");
        File.ReadAllText(Path.Join(_run, "application.properties")).Should().Contain("jcl.datasets.root=");
    }

    // Without these the first compile fails on @ConfigProperty and the gate spends an AI repair round.
    [Fact]
    public void QuarkusConversionDeclaresTheStandardQuarkusApisItImports()
    {
        Write("com/x/SynrptService.java", """
            package com.x;
            import jakarta.enterprise.context.ApplicationScoped;
            import jakarta.inject.Inject;
            import jakarta.transaction.Transactional;
            import jakarta.ws.rs.GET;
            import org.eclipse.microprofile.config.inject.ConfigProperty;
            import org.eclipse.microprofile.rest.client.inject.RestClient;
            import org.eclipse.microprofile.faulttolerance.Retry;
            import io.smallrye.mutiny.Uni;
            import io.quarkus.scheduler.Scheduled;
            import io.quarkus.runtime.QuarkusApplication;
            public class SynrptService {}
            """);

        JavaProjectScaffold.Write(_run, "com.x");

        var document = System.Xml.Linq.XDocument.Parse(File.ReadAllText(Path.Join(_run, "pom.xml")));
        var ns = document.Root!.Name.Namespace;
        document.Descendants(ns + "dependency")
            .Select(d => $"{d.Element(ns + "groupId")!.Value}:{d.Element(ns + "artifactId")!.Value}:{d.Element(ns + "scope")?.Value}")
            .Should().BeEquivalentTo(
                "jakarta.enterprise:jakarta.enterprise.cdi-api:",
                "jakarta.inject:jakarta.inject-api:",
                "jakarta.transaction:jakarta.transaction-api:",
                "jakarta.ws.rs:jakarta.ws.rs-api:",
                "org.eclipse.microprofile.config:microprofile-config-api:",
                "org.eclipse.microprofile.rest.client:microprofile-rest-client-api:",
                "org.eclipse.microprofile.fault-tolerance:microprofile-fault-tolerance-api:",
                "io.smallrye.reactive:mutiny:",
                "io.quarkus:quarkus-scheduler-api:provided",
                "io.quarkus:quarkus-core:provided");
        document.Root.Element(ns + "parent").Should().BeNull();
    }

    [Fact]
    public void LeavesAHandWrittenBuildAlone()
    {
        Write("pom.xml", "<project>mine</project>");
        Write("application.properties", "jcl.datasets.root=/data\n");

        JavaProjectScaffold.Write(_run, "com.x", "com.x.jobs.JclBatchApplication").Should().BeEmpty();

        File.ReadAllText(Path.Join(_run, "pom.xml")).Should().Be("<project>mine</project>");
        File.ReadAllText(Path.Join(_run, "application.properties")).Should().Be("jcl.datasets.root=/data\n");
    }

    [Fact]
    public void SpringTargetWritesBootApplicationAndUpdatesItsBuildWithoutIntroducingBatchOrQuarkus()
    {
        JavaProjectScaffold.Write(_run, "com.x", framework: "Spring");
        Write("com/x/AccountService.java", """
            package com.x;
            import org.springframework.stereotype.Service;
            import org.springframework.jdbc.core.JdbcTemplate;
            import org.springframework.transaction.annotation.Transactional;
            import org.springframework.web.bind.annotation.RestController;
            """);
        JavaProjectScaffold.Write(_run, "com.x", framework: "Spring");

        var pom = File.ReadAllText(Path.Join(_run, "pom.xml"));
        pom.Should().Contain("spring-boot-starter-parent")
            .And.Contain("spring-boot-starter-web")
            .And.Contain("<mainClass>com.x.ModernizedApplication</mainClass>")
            .And.NotContain("spring-boot-starter-batch")
            .And.NotContain("quarkus")
            .And.NotContain("<artifactId>h2</artifactId>");
        var document = System.Xml.Linq.XDocument.Parse(pom);
        var ns = document.Root!.Name.Namespace;
        document.Descendants(ns + "artifactId").Count(n => n.Value == "spring-boot-starter-jdbc")
            .Should().Be(1);
        File.ReadAllText(Path.Join(_run, "com/x/ModernizedApplication.java"))
            .Should().Contain("@SpringBootApplication").And.Contain("SpringApplication.run");
        File.Exists(Path.Join(_run, "application.properties")).Should().BeFalse();
    }

    [Fact]
    public void ImportedH2DriverIsACompileDependencyWithoutDuplicatingTheBatchRuntimeDependency()
    {
        Write("com/x/A.java", "package com.x;\nimport org.h2.jdbcx.JdbcDataSource;\npublic class A {}");
        foreach (var mainClass in new string?[] { null, "com.x.jobs.JclBatchApplication" })
        {
            JavaProjectScaffold.Write(_run, "com.x", mainClass, framework: "Spring");
            var document = System.Xml.Linq.XDocument.Parse(File.ReadAllText(Path.Join(_run, "pom.xml")));
            var ns = document.Root!.Name.Namespace;
            var dependency = document.Descendants(ns + "dependency")
                .Where(element => element.Element(ns + "artifactId")?.Value == "h2")
                .Should().ContainSingle().Subject;
            dependency.Element(ns + "scope").Should().BeNull();
            dependency.Element(ns + "version")!.Value.Should().Be("2.3.232");
        }
    }

    [Fact]
    public void SpringTargetDoesNotModifyAnExistingUserProject()
    {
        Write("pom.xml", "<project>custom</project>");
        JavaProjectScaffold.Write(_run, "com.x", framework: "Spring").Should().BeEmpty();
        File.ReadAllText(Path.Join(_run, "pom.xml")).Should().Be("<project>custom</project>");
        File.Exists(Path.Join(_run, "com/x/ModernizedApplication.java")).Should().BeFalse();
    }

    [Fact]
    public void RewritesItsOwnBuild()
    {
        JavaProjectScaffold.Write(_run, "com.x", "com.x.jobs.JclBatchApplication");
        Write("com/x/A.java", "import jakarta.inject.Inject;\n");

        JavaProjectScaffold.Write(_run, "com.x", "com.x.jobs.JclBatchApplication").Should().HaveCount(2);

        File.ReadAllText(Path.Join(_run, "pom.xml")).Should().Contain("jakarta.inject-api");
    }
    // A Java program told to declare a callee's interface could only nest it in its own class, where
    // the other callers could not see it. The interface is now written from the COBOL, once.
    [Fact]
    public void CallTargetInterfacesAreWrittenOnceAndImportedWhereUsed()
    {
        var source = Path.Join(_run, "cobol");
        Directory.CreateDirectory(source);
        File.WriteAllText(Path.Join(source, "CALLER.cbl"),
            "       PROCEDURE DIVISION.\n           EXEC CICS LINK PROGRAM('INQCUST') END-EXEC\n");
        File.WriteAllText(Path.Join(source, "INQCUST.cbl"),
            "       LINKAGE SECTION.\n       01 DFHCOMMAREA.\n          COPY INQCUSTZ.\n       PROCEDURE DIVISION USING DFHCOMMAREA.\n");
        var registry = CallTargetRegistry.Build(source);
        Write("com/m/app/Caller.java",
            "package com.m.app;\n\npublic class Caller {\n    private final IInqcustService inqcust = null;\n\n" +
            "    @FunctionalInterface\n    public static interface IInqcustService {\n        void run(String area);\n    }\n}\n");
        Write("com/m/app/IInqcustService.java", "package com.m.app;\n\npublic interface IInqcustService {\n    void go();\n}\n");

        var written = JavaProjectScaffold.WriteCallTargetContracts(_run, registry, "com.m.shared");

        written.Should().ContainSingle().Which.Should().EndWith(Path.Join("shared", "IInqcustService.java"));
        File.ReadAllText(written[0]).Should().Contain("package com.m.shared;")
            .And.Contain("void ExecuteAsync(Inqcustz dfhcommarea);");
        var caller = File.ReadAllText(Path.Join(_run, "com/m/app/Caller.java"));
        caller.Should().Contain("import com.m.shared.IInqcustService;")
            .And.NotContain("interface IInqcustService").And.NotContain("@FunctionalInterface")
            .And.Contain("private final IInqcustService inqcust");
        File.Exists(Path.Join(_run, "com/m/app/IInqcustService.java")).Should().BeFalse();
    }

    [Fact]
    public void ADiagnosticStubWithoutATypeSurvivesTheInterfaceCleanup()
    {
        var source = Path.Join(_run, "cobol");
        Directory.CreateDirectory(source);
        File.WriteAllText(Path.Join(source, "CALLER.cbl"),
            "       PROCEDURE DIVISION.\n           EXEC CICS LINK PROGRAM('INQCUST') END-EXEC\n");
        File.WriteAllText(Path.Join(source, "INQCUST.cbl"),
            "       LINKAGE SECTION.\n       01 DFHCOMMAREA.\n          COPY INQCUSTZ.\n       PROCEDURE DIVISION USING DFHCOMMAREA.\n");
        Write("com/m/app/Inqcust.java", "// CONVERSION DID NOT PRODUCE USABLE JAVA\n/*\npackage com.m.app;\n*/\n");

        JavaProjectScaffold.WriteCallTargetContracts(_run, CallTargetRegistry.Build(source), "com.m.shared");

        File.Exists(Path.Join(_run, "com/m/app/Inqcust.java")).Should().BeTrue();
    }

    // A real Java run wrote its own TS-queue store on a Redis client the project did not include, and
    // the build failed. The CICS runtime types are now generated, but only for code that uses them.
    [Fact]
    public void CicsRuntimeTypesAreWrittenOnlyWhenTheCodeUsesThem()
    {
        var source = Path.Join(_run, "cobol");
        Directory.CreateDirectory(source);
        var registry = CallTargetRegistry.Build(source);
        Write("com/m/app/Plain.java", "package com.m.app;\n\npublic class Plain {\n}\n");
        JavaProjectScaffold.WriteCallTargetContracts(_run, registry, "com.m.shared").Should().BeEmpty();

        Write("com/m/app/Lgstsq.java",
            "package com.m.app;\n\npublic class Lgstsq {\n    @Inject ICicsTsQueueService queues;\n}\n");
        Write("com/m/app/InMemoryCicsTsQueueService.java",
            "package com.m.app;\n\npublic class InMemoryCicsTsQueueService implements ICicsTsQueueService {\n    int n;\n}\n");

        var written = JavaProjectScaffold.WriteCallTargetContracts(_run, registry, "com.m.shared");

        written.Select(Path.GetFileName).Should().BeEquivalentTo("CicsConditionException.java",
            "ICicsTsQueueService.java", "CicsTsItem.java", "InMemoryCicsTsQueueService.java");
        File.ReadAllText(Path.Join(_run, "com/m/app/Lgstsq.java"))
            .Should().Contain("import com.m.shared.ICicsTsQueueService;");
        File.Exists(Path.Join(_run, "com/m/app/InMemoryCicsTsQueueService.java")).Should().BeFalse();
        File.ReadAllText(written.Single(f => f.EndsWith("InMemoryCicsTsQueueService.java", StringComparison.Ordinal)))
            .Should().Contain("package com.m.shared;").And.Contain("@Singleton");
    }
}
