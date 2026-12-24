using System;
using System.Collections.Generic;
using System.Runtime.InteropServices;
using System.Text;

namespace DotCL;

/// <summary>
/// The process environment as C code sees it. .NET keeps its own copy of the environment on Unix
/// (Environment.GetEnvironmentVariable reads it, SetEnvironmentVariable changes only it), so a
/// variable that foreign code sets with setenv(3) (osicat, CFFI) is invisible to GETENV, and one
/// that SETENV sets is invisible to foreign code. These go through libc as well, where there is one.
/// </summary>
internal static class NativeEnv
{
    private static readonly bool Unix = !RuntimeInformation.IsOSPlatform(OSPlatform.Windows);

    [DllImport("libc", EntryPoint = "getenv")]
    private static extern IntPtr c_getenv(IntPtr name);

    [DllImport("libc", EntryPoint = "setenv")]
    private static extern int c_setenv(IntPtr name, IntPtr value, int overwrite);

    [DllImport("libc", EntryPoint = "unsetenv")]
    private static extern int c_unsetenv(IntPtr name);

    private static IntPtr Utf8Z(string s)
    {
        var bytes = Encoding.UTF8.GetBytes(s);
        var p = Marshal.AllocHGlobal(bytes.Length + 1);
        Marshal.Copy(bytes, 0, p, bytes.Length);
        Marshal.WriteByte(p, bytes.Length, 0);
        return p;
    }

    private static string Utf8String(IntPtr p)
    {
        int n = 0;
        while (Marshal.ReadByte(p, n) != 0) n++;
        var bytes = new byte[n];
        Marshal.Copy(p, bytes, 0, n);
        return Encoding.UTF8.GetString(bytes);
    }

    // There are two writers: .NET code changes only the managed copy, foreign code only the C
    // library's. The side that changed last wins. A change is noticed against what was seen before,
    // and at first against what Initialize found, so it must run before any code that could change
    // either side.
    private static readonly object Sync = new();
    private static readonly Dictionary<string, (string? Managed, string? Libc, bool FromLibc)> Seen
        = new(StringComparer.Ordinal);
    private static System.Collections.IDictionary? _initial;

    public static void Initialize()
    {
        if (!Unix || _initial != null) return;
        lock (Sync)
        {
            var initial = Environment.GetEnvironmentVariables();
            // A variable the two sides already disagree on (a host set it through .NET before it
            // initialized the runtime) starts out as the managed value.
            foreach (System.Collections.DictionaryEntry e in initial)
                if (TryLibcGet((string)e.Key, out var c) && c != (string?)e.Value)
                    Seen[(string)e.Key] = ((string?)e.Value, c, false);
            _initial = initial;
        }
    }

    private static bool TryLibcGet(string name, out string? value)
    {
        value = null;
        IntPtr n = IntPtr.Zero;
        try
        {
            n = Utf8Z(name);
            var p = c_getenv(n);
            if (p != IntPtr.Zero) value = Utf8String(p);
            return true;
        }
        catch (Exception) { return false; } // no libc entry point: the managed copy is all there is
        finally { if (n != IntPtr.Zero) Marshal.FreeHGlobal(n); }
    }

    private static bool Tracked(string name) => Unix && name.Length > 0 && name.IndexOf('=') < 0;

    /// <summary>The value of NAME on the side, .NET or libc, that changed it last; null when unset there.</summary>
    public static string? Get(string name)
    {
        if (!Tracked(name)) return Environment.GetEnvironmentVariable(name);
        lock (Sync)
        {
            var managed = Environment.GetEnvironmentVariable(name);
            if (!TryLibcGet(name, out var libc)) return managed;
            var initial = _initial?[name] as string;
            if (!Seen.TryGetValue(name, out var seen)) seen = (initial, initial, false);
            bool fromLibc = seen.FromLibc;
            if (managed != seen.Managed) fromLibc = false;
            else if (libc != seen.Libc) fromLibc = true;
            var now = (managed, libc, fromLibc);
            if (now != seen) Seen[name] = now;
            return fromLibc ? libc : managed;
        }
    }

    public static void Set(string name, string value) => Write(name, value);

    public static void Unset(string name) => Write(name, null);

    private static void Write(string name, string? value)
    {
        if (!Tracked(name)) { Environment.SetEnvironmentVariable(name, value); return; }
        lock (Sync)
        {
            Environment.SetEnvironmentVariable(name, value);
            IntPtr n = IntPtr.Zero, v = IntPtr.Zero;
            try
            {
                n = Utf8Z(name);
                if (value == null) c_unsetenv(n);
                else { v = Utf8Z(value); c_setenv(n, v, 1); }
            }
            catch (Exception) { }
            finally
            {
                if (n != IntPtr.Zero) Marshal.FreeHGlobal(n);
                if (v != IntPtr.Zero) Marshal.FreeHGlobal(v);
            }
            if (TryLibcGet(name, out var libc))
                Seen[name] = (Environment.GetEnvironmentVariable(name), libc, false);
        }
    }
}
