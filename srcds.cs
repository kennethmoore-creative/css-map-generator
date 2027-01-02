// A stand-in for srcds_win64.exe, which a Steam update removed: it starts the server library the
// game still ships (bin/x64/dedicated.dll). playtest.py compiles it with the C# compiler in Windows.
// It must be built as a windowless program: the library quits if a console is already open.
using System;
using System.IO;
using System.Runtime.InteropServices;

class Srcds {
  [DllImport("kernel32", CharSet = CharSet.Ansi, SetLastError = true)] static extern IntPtr LoadLibraryEx(string file, IntPtr unused, uint flags);
  [DllImport("kernel32", CharSet = CharSet.Ansi)] static extern IntPtr GetProcAddress(IntPtr library, string name);
  [DllImport("kernel32", CharSet = CharSet.Ansi)] static extern IntPtr GetModuleHandle(string name);
  [UnmanagedFunctionPointer(CallingConvention.Cdecl)] delegate int DedicatedMain(IntPtr instance, IntPtr previous, [MarshalAs(UnmanagedType.LPStr)] string command, int show);

  [STAThread] static int Main() {
    string root = Path.GetDirectoryName(System.Reflection.Assembly.GetExecutingAssembly().Location), bin = Path.Combine(root, "bin", "x64");
    Environment.SetEnvironmentVariable("PATH", bin + ";" + Path.Combine(root, "bin") + ";" + Environment.GetEnvironmentVariable("PATH"));
    Directory.SetCurrentDirectory(root);
    IntPtr library = LoadLibraryEx(Path.Combine(bin, "dedicated.dll"), IntPtr.Zero, 8);
    if (library == IntPtr.Zero) return 2;
    IntPtr entry = GetProcAddress(library, "DedicatedMain");
    if (entry == IntPtr.Zero) return 3;
    return ((DedicatedMain)Marshal.GetDelegateForFunctionPointer(entry, typeof(DedicatedMain)))(GetModuleHandle(null), IntPtr.Zero, Environment.CommandLine, 1);
  }
}
