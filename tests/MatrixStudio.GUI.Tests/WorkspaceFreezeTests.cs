using System.Globalization;
using System.Text.Json.Nodes;
using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// The workspace format, frozen in v1.0 (docs/COMPATIBILITY.md, section 1.3). Every released workspace keeps its
/// content and its result; versions the program does not know are refused; and a new field cannot go into the file
/// without a new format version.
/// </summary>
[TestClass]
public sealed class WorkspaceFreezeTests
{
    /// <summary>One file of the "workspaces" folder: what it holds, and the first output of its calculation.</summary>
    /// <param name="Options">Scalar, exponent, tolerance and steps; the other options are the defaults in every file.</param>
    /// <param name="Output">The first output's name and cells (rows by ";", cells by ","); "-" when the result has cases only.</param>
    private sealed record Sample(string File, int Version, string Operation, string Mode, string A, string B,
        string Options, string Output, string Cells, int Cases);

    // Read from the files with v1.0 on 2026-12-21; the floating-point cells as written then (compared within 1e-9).
    private static readonly Sample[] Samples =
    [
        new("v0.2.0-least-squares-float", 1, "least-squares", "float", "1,0;1,1;1,2", "1;1;4", "s=1 e=5 t=1e-9 steps=False", "solution", "0.5000000000000002;1.5000000000000004", 0),
        new("v0.2.0-power-exact", 1, "power", "exact", "1/2,1;0,3", "1,0;0,1", "s=1 e=5 t=1e-12 steps=False", "result", "1/32,1555/16;0,243", 0),
        new("v0.2.0-solve-exact", 1, "solve", "exact", "1/2,3;4,5/7", "1;2/3", "s=1 e=2 t=1e-12 steps=False", "solution", "18/163;154/489", 0),
        new("v0.2.0-svd-float", 1, "svd", "float", "1,2;3,4;5,6.5", "1,0;0,1", "s=1 e=5 t=1e-12 steps=False", "U",
            "-0.22330914878964223,0.9669444187311544,0.12309149097933181;-0.5074636678955181,-0.007508884190406979,-0.8616404368553291;-0.832234131619746,-0.254876652015999,0.49236596391733123", 0),
        new("v0.3.0-multiply-exact", 2, "multiply", "exact", "1/2+1/3,2^3;4,5/7", "2,0;1,3*4", "s=1 e=2 t=1e-12 steps=False", "result", "29/3,96;61/7,60/7", 0),
        new("v0.4.0-lu-float", 2, "lu", "float", "sqrt(2),1;pi/2,3", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "P", "0,1;1,0", 0),
        new("v0.5.0-subspaces-exact", 3, "subspaces", "exact", "1,2,1/3;2,4,2/3", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "rank", "1", 0),
        new("v0.6.0-char-poly-exact", 4, "char-poly", "exact", "2,1/2;1,3", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "p(λ)", "1,-5,11/2", 0),
        new("v0.6.0-eigen-exact", 4, "eigen", "exact", "1,1;1,0", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "p(λ)", "1,-1,-1", 0),
        new("v0.6.0-eigen-float", 1, "eigen", "float", "2,1;1,3", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "λ", "1.381966011250105;3.618033988749895", 0),
        new("v0.7.0-matrix-exp-float", 5, "matrix-exp", "float", "0,1;-1,0", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "e^A",
            "0.5403023058681399,0.8414709848078965;-0.8414709848078964,0.5403023058681397", 0),
        new("v0.7.0-min-poly-exact", 5, "min-poly", "exact", "2,1;0,2", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "m(λ)", "1,-4,4", 0),
        new("v0.7.0-svd-float", 1, "svd", "float", "1,2;3,4", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "U",
            "-0.4045535848337569,-0.9145142956773045;-0.9145142956773045,0.4045535848337569", 0),
        new("v0.8.0-eigen-exact", 4, "eigen", "exact", "2,1;1,2", "1,0;0,1", "s=1 e=2 t=1e-12 steps=True", "p(λ)", "1,-4,3", 0),
        new("v0.8.0-length-exact", 6, "length", "exact", "2,1", "1,0;0,1", "s=1 e=2 t=1e-12 steps=True", "result", "√5", 0),
        new("v0.8.0-orth-diag-float", 6, "orth-diag", "float", "2,1;1,2", "1,0;0,1", "s=1 e=2 t=1e-12 steps=True", "Q",
            "0.7071067811865475,0.7071067811865475;0.7071067811865475,-0.7071067811865475", 0),
        new("v0.8.0-projection-exact", 6, "projection-matrix", "exact", "2,1;1,2", "1,0;0,1", "s=1 e=2 t=1e-12 steps=True", "P", "1,0;0,1", 0),
        new("v0.8.0-svd-exact", 6, "svd", "exact", "2,1;1,2", "1,0;0,1", "s=1 e=2 t=1e-12 steps=True", "U", "√2/2,-√2/2;√2/2,√2/2", 0),
        new("v0.8.0-svd-float", 1, "svd", "float", "2,1;1,2", "1,0;0,1", "s=1 e=2 t=1e-12 steps=True", "U",
            "-0.7071067811865476,-0.7071067811865475;-0.7071067811865475,0.7071067811865477", 0),
        new("v0.9.0-inverse-parametric-exact", 7, "inverse", "exact", "k,1,1;1,k,1;1,1,k", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "-", "-", 3),
        new("v0.9.0-quadratic-form-parametric-exact", 7, "quadratic-form", "exact", "1,k;k,4", "1,0;0,1", "s=1 e=2 t=1e-12 steps=False", "Δ", "1;-k^2+4", 5),
        new("v0.9.0-substitute-exact", 7, "substitute", "exact", "k,1/2;k^2-1,2k", "1,0;0,1", "s=-2 e=2 t=1e-12 steps=False", "result", "-2,1/2;3,-4", 0),
    ];

    /// <summary>
    /// The fields of the newest format version, as saved. Adding a field to WorkspaceFile or WorkspaceOptions fails
    /// FieldsBelongToAFormatVersion until the field gets a new version: older versions ignore fields they do not know
    /// (UnknownFieldsOfVersion7AreIgnored), so a new field under an old number would be read wrongly by them, silently.
    /// </summary>
    private static readonly Dictionary<int, (string[] File, string[] Options)> FieldsOfVersion = new()
    {
        [7] = (["Version", "A", "B", "Mode", "Operation", "Options"],
            ["Scalar", "Exponent", "Rows", "Columns", "Minimum", "Maximum", "Seed", "Tolerance", "ShowSteps",
             "MinorRow", "MinorColumn", "ExpandAlongColumn", "ExpansionIndex", "IntegerBasis"]),
    };

    private static string Folder => Path.Combine(AppContext.BaseDirectory, "workspaces");
    private static string Cells(string[][] matrix) => string.Join(";", matrix.Select(row => string.Join(",", row)));

    private static CalculationResult Calculate(WorkspaceFile file) => MatrixEngine.Calculate(new CalculationRequest
    {
        Operation = file.Operation, Mode = file.Mode == "exact" ? ArithmeticMode.Exact : ArithmeticMode.Float, A = file.A, B = file.B,
        Scalar = file.Options!.Scalar, Exponent = int.Parse(file.Options.Exponent, CultureInfo.InvariantCulture), ShowSteps = file.Options.ShowSteps
    });

    /// <summary>Reads JSON text as a workspace file, through a file as the GUI does.</summary>
    private static WorkspaceFile Read(string json)
    {
        string path = Path.Combine(Path.GetTempPath(), $"matrix-freeze-{Guid.NewGuid():N}.matrixstudio");
        File.WriteAllText(path, json);
        try { return WorkspaceViewModel.ReadWorkspace(path); }
        finally { File.Delete(path); }
    }

    private static JsonObject Version7() =>
        JsonNode.Parse(File.ReadAllText(Path.Combine(Folder, "v0.9.0-substitute-exact.matrixstudio")))!.AsObject();

    [TestMethod]
    public void EveryReleasedWorkspaceKeepsItsContent()
    {
        var files = Directory.GetFiles(Folder, "*.matrixstudio").Select(Path.GetFileNameWithoutExtension).Order(StringComparer.Ordinal).ToArray();
        // A file added to the folder needs its row here.
        CollectionAssert.AreEqual(Samples.Select(sample => sample.File).ToArray(), files);
        foreach (var sample in Samples)
        {
            var file = WorkspaceViewModel.ReadWorkspace(Path.Combine(Folder, sample.File + ".matrixstudio"));
            string name = sample.File;
            Assert.AreEqual(sample.Version, file.Version, name);
            Assert.AreEqual(sample.Operation, file.Operation, name);
            Assert.AreEqual(sample.Mode, file.Mode, name);
            Assert.AreEqual(sample.A, Cells(file.A), name);
            Assert.AreEqual(sample.B, Cells(file.B), name);
            var o = file.Options!;
            Assert.AreEqual(sample.Options, $"s={o.Scalar} e={o.Exponent} t={o.Tolerance} steps={o.ShowSteps}", name);
            Assert.AreEqual(new WorkspaceOptions(o.Scalar, o.Exponent, "3", "3", "0", "1", "", o.Tolerance, o.ShowSteps), o, name);
            // Saved today, the same content gets the same number.
            var mode = file.Mode == "exact" ? ArithmeticMode.Exact : ArithmeticMode.Float;
            Assert.AreEqual(file.Version, WorkspaceViewModel.VersionFor(file.Operation, file.A, file.B, o.Scalar, mode), name);

            var result = Calculate(file);
            Assert.AreEqual(sample.Cases, result.Cases?.Length ?? 0, name);
            if (sample.Output == "-")
            {
                Assert.IsEmpty(result.Outputs, name);
                continue;
            }
            Assert.AreEqual(sample.Output, result.Outputs[0].Name, name);
            if (sample.Mode == "exact") Assert.AreEqual(sample.Cells, Cells(result.Outputs[0].Cells), name);
            else
            {
                // Floating point: the values, not the last digits (section 3 of COMPATIBILITY).
                double[] expected = [.. sample.Cells.Split(';', ',').Select(cell => double.Parse(cell, CultureInfo.InvariantCulture))];
                double[] actual = [.. result.Outputs[0].Cells.SelectMany(row => row).Select(cell => double.Parse(cell, CultureInfo.InvariantCulture))];
                Assert.HasCount(expected.Length, actual, name);
                for (int i = 0; i < expected.Length; i++)
                    Assert.AreEqual(expected[i], actual[i], 1e-9 * Math.Max(1, Math.Abs(expected[i])), $"{name} cell {i}");
            }
        }
        CollectionAssert.AreEqual(new[] { 1, 2, 3, 4, 5, 6, 7 }, Samples.Select(sample => sample.Version).Distinct().Order().ToArray());
    }

    [TestMethod]
    public void VersionsTheProgramDoesNotKnowAreRefused()
    {
        Assert.AreEqual(7, Read(Version7().ToJsonString()).Version);   // the file itself is fine
        var refused = new (string What, Action<JsonObject> Change)[]
        {
            ("8", json => json["Version"] = 8),
            ("999", json => json["Version"] = 999),
            ("0", json => json["Version"] = 0),
            ("-1", json => json["Version"] = -1),
            ("missing", json => json.Remove("Version")),
            ("null", json => json["Version"] = null),
            ("\"7\"", json => json["Version"] = "7"),
            ("7.5", json => json["Version"] = 7.5),
            ("1e30", json => json["Version"] = JsonNode.Parse("1e30")),
            ("2147483648", json => json["Version"] = JsonNode.Parse("2147483648")),
        };
        foreach (var (what, change) in refused)
        {
            var json = Version7();
            change(json);
            // Any exception: the GUI shows it and keeps what it has (FileAction), nothing of the file is used.
            Assert.Throws<Exception>(() => Read(json.ToJsonString()), $"Version {what} was not refused.");
        }
    }

    [TestMethod]
    public void UnknownFieldsOfVersion7AreIgnored()
    {
        // As v0.9.0 does (same reader): the file opens, the unknown fields are dropped, the rest is unchanged.
        var plain = Read(Version7().ToJsonString());
        var json = Version7();
        json["Future"] = new JsonObject { ["Value"] = 1 };
        json["Options"]!.AsObject()["FutureOption"] = "x";
        var read = Read(json.ToJsonString());
        Assert.AreEqual(7, read.Version);
        Assert.AreEqual(Cells(plain.A), Cells(read.A));
        Assert.AreEqual(Cells(plain.B), Cells(read.B));
        Assert.AreEqual(plain.Operation, read.Operation);
        Assert.AreEqual(plain.Mode, read.Mode);
        Assert.AreEqual(plain.Options, read.Options);
    }

    [TestMethod]
    public void FieldsBelongToAFormatVersion()
    {
        // The newest version the reader takes is the newest one with its fields listed here.
        int newest = Enumerable.Range(1, 50).Where(version =>
        {
            var json = Version7();
            json["Version"] = version;
            try { Read(json.ToJsonString()); return true; }
            catch (InvalidDataException) { return false; }
        }).Max();
        Assert.AreEqual(FieldsOfVersion.Keys.Max(), newest,
            "The reader takes a new format version: list its fields in FieldsOfVersion.");

        // What SaveWorkspace writes, every field set.
        string path = Path.Combine(Path.GetTempPath(), $"matrix-freeze-{Guid.NewGuid():N}.matrixstudio");
        try
        {
            WorkspaceViewModel.SaveWorkspace(path, new WorkspaceFile(newest, [["1"]], [["1"]], "exact", "add",
                new WorkspaceOptions("1", "2", "3", "3", "0", "1", "", "1e-12", false, "1", "1", false, "1", false)));
            var saved = JsonNode.Parse(File.ReadAllText(path))!.AsObject();
            var (fileFields, optionFields) = FieldsOfVersion[newest];
            const string rule = "A new workspace field needs a new format version: raise the newest version the reader takes, make "
                + "VersionFor return it for content that uses the field, and list the fields of that version in FieldsOfVersion "
                + "(docs/COMPATIBILITY.md, section 1.3).";
            CollectionAssert.AreEqual(fileFields, saved.Select(field => field.Key).ToArray(), rule);
            CollectionAssert.AreEqual(optionFields, saved["Options"]!.AsObject().Select(field => field.Key).ToArray(), rule);
        }
        finally { File.Delete(path); }
    }
}
