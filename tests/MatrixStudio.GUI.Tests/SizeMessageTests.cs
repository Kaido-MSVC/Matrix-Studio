using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// v0.7.0 stage 1 made Core's size limits a parameter. The GUI keeps the defaults and translates size messages by
/// their full English text, so the messages Core writes with the defaults must still be the ones it knows.
/// </summary>
[TestClass]
public sealed class SizeMessageTests
{
    [TestMethod]
    public void DefaultSizeMessagesStayTranslated()
    {
        var zh = new LocalText("zh");
        static string Error(string operation, ArithmeticMode mode, int rows) => Assert.ThrowsExactly<ArgumentException>(() =>
            MatrixEngine.Calculate(new CalculationRequest { Operation = operation, Mode = mode, A = Enumerable.Repeat(new[] { "1" }, rows).ToArray() })).Message;
        Assert.AreEqual("尺寸超過上限（每軸 1,000、共 1,000,000 格）。", OperationText.Message(Error("subspaces", ArithmeticMode.Float, 1001), zh));
        Assert.AreEqual("尺寸超過上限（每軸 64、共 4,096 格）。", OperationText.Message(Error("transpose", ArithmeticMode.Exact, 65), zh));
        Assert.AreEqual("Dimensions exceed bounds (2000 per axis, 1000000 cells).", Error("transpose", ArithmeticMode.Float, 2001));
    }
}
