using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class WorkspaceTests
{
    [TestMethod]
    public void EditorPreservesCellsOnResizeAndPaste()
    {
        var editor = new MatrixEditorModel([["1", "2"], ["3", "4"]]);
        editor.Resize(3, 3);
        Assert.AreEqual("4", editor.Cells[1][1]);
        Assert.AreEqual("0", editor.Cells[2][2]);
        editor.Paste(2, 2, [["1/3", "2/3"], ["3/4", "4/5"]]);
        Assert.AreEqual(4, editor.Rows);
        Assert.AreEqual(4, editor.Columns);
        Assert.AreEqual("4/5", editor.Cells[3][3]);
        Assert.AreEqual("1", editor.Cells[0][0]);
    }

    [TestMethod]
    public async Task CalculationAndHistory()
    {
        var model = new WorkspaceViewModel();
        model.Swap();
        Assert.AreEqual("2", model.B.Cells[0][0]);
        var request = new CalculationRequest { A = model.A.Cells, B = model.B.Cells };
        await model.CalculateAsync(request);
        Assert.IsFalse(model.IsBusy);
        Assert.AreEqual("3", model.Result!.Outputs[0].Cells[0][0]);
        Assert.HasCount(1, model.History);
        model.Close();
        await Assert.ThrowsExactlyAsync<InvalidOperationException>(() => model.CalculateAsync(request));
    }

    [TestMethod]
    public void WorkspaceAndLocalization()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "work.matrixstudio");
            var model = new WorkspaceViewModel();
            model.A.Cells[0][0] = "2/3";
            model.B.Cells[0][0] = "";
            WorkspaceViewModel.SaveWorkspace(path, new(1, model.A.Cells, model.B.Cells, "exact", "solve",
                new("1", "2", "3", "3", "0", "1", "17", "1e-12", true)));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual("2/3", loaded.A[0][0]);
            Assert.AreEqual("solve", loaded.Operation);
            Assert.AreEqual("", loaded.B[0][0]);
            Assert.AreEqual("17", loaded.Options!.Seed);
            Assert.AreEqual("Add", new LocalText("en").Operation("add"));
            Assert.AreEqual("加法", new LocalText("zh").Operation("add"));
            Assert.AreEqual("加算", new LocalText("ja").Operation("add"));
        }
        finally { folder.Delete(true); }
    }
}
