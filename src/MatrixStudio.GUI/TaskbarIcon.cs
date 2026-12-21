using System.Diagnostics;
using System.Runtime.InteropServices;
using Microsoft.UI.Windowing;

namespace MatrixStudio.Gui;

internal static class TaskbarIcon
{
    private const string AppId = "KaidoMSVC.MatrixStudio";
    private const uint RelaunchCommand = 2;
    private const uint RelaunchIconResource = 3;
    private const uint RelaunchDisplayNameResource = 4;
    private const uint AppUserModelId = 5;
    private static readonly Guid PropertySet = new("9F4C2855-9F79-4B39-A8D0-E1D42DE1D5F3");

    internal static void Apply(AppWindow window, string iconPath)
    {
        if (Environment.ProcessPath is not { } executable) return;

        var handle = Microsoft.UI.Win32Interop.GetWindowFromWindowId(window.Id);
        try
        {
            Update(handle, executable, iconPath);
            window.Closing += (_, _) =>
            {
                try { Update(handle, null, null); }
                catch (COMException error) { Debug.WriteLine(error); }
            };
        }
        catch (COMException error) { Debug.WriteLine(error); }
    }

    private static void Update(nint handle, string? executable, string? iconPath)
    {
        Guid interfaceId = typeof(IPropertyStore).GUID;
        Marshal.ThrowExceptionForHR(SHGetPropertyStoreForWindow(handle, in interfaceId, out var store));
        try
        {
            // Explorer reads the relaunch properties when the window joins its taskbar group.
            Set(store, RelaunchCommand, executable is null ? null : $"\"{executable}\"");
            Set(store, RelaunchDisplayNameResource, executable is null ? null : "Matrix Studio");
            Set(store, RelaunchIconResource, iconPath is null ? null : $"{iconPath},0");
            Set(store, AppUserModelId, executable is null ? null : AppId);
        }
        finally { Marshal.ReleaseComObject(store); }
    }

    private static void Set(IPropertyStore store, uint id, string? text)
    {
        var key = new PropertyKey { FormatId = PropertySet, Id = id };
        var value = new PropVariant();
        if (text is not null)
        {
            value.Type = (ushort)VarEnum.VT_LPWSTR;
            value.Text = Marshal.StringToCoTaskMemUni(text);
        }
        try { store.SetValue(in key, in value); }
        finally { Marshal.FreeCoTaskMem(value.Text); }
    }

    // Only from System32, never from the application folder (CA5392).
    [DllImport("shell32.dll", ExactSpelling = true)]
    [DefaultDllImportSearchPaths(DllImportSearchPath.System32)]
    private static extern int SHGetPropertyStoreForWindow(nint hwnd, in Guid iid, out IPropertyStore store);

    [StructLayout(LayoutKind.Sequential)]
    private struct PropertyKey
    {
        public Guid FormatId;
        public uint Id;
    }

    [StructLayout(LayoutKind.Explicit, Size = 24)]
    private struct PropVariant
    {
        [FieldOffset(0)] public ushort Type;
        [FieldOffset(8)] public nint Text;
    }

    [ComImport, Guid("886D8EEB-8CF2-4446-8D02-CDBA1DBDCF99")]
    [InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
    private interface IPropertyStore
    {
        void GetCount(out uint count);
        void GetAt(uint index, out PropertyKey key);
        void GetValue(in PropertyKey key, out PropVariant value);
        void SetValue(in PropertyKey key, in PropVariant value);
    }
}
