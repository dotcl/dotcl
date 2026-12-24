#if !NETSTANDARD2_0
namespace DotCL;

/// <summary>
/// Whether a ReadyToRun image was compiled in a version bubble with a build of
/// DotCL.Runtime other than the one running. crossgen2 --inputbubble inlines
/// Runtime code into the image, so the image is bound to that exact build: the
/// .NET loader stops the process ("MVID mismatch") when the build differs. The
/// image lists the MVIDs it was bubbled with in its ManifestAssemblyMvids
/// section; this reads that list so the caller can load the image without its
/// precompiled code instead of dying.
/// </summary>
internal static class R2rBubble
{
    const int ManifestAssemblyMvids = 118;

    /// <summary>True when PATH is a ReadyToRun image with a bubble MVID list that
    /// does not contain this runtime's MVID. False for anything else, including a
    /// file that cannot be read as a PE image.</summary>
    internal static bool RuntimeMismatch(string path)
    {
        // The PE headers are read by hand: System.Reflection.PortableExecutable's
        // PEReader builds immutable arrays of generic value types, whose code is
        // compiled at every start-up for a check that needs three directory entries.
        try
        {
            using var fs = File.OpenRead(path);
            using var br = new BinaryReader(fs);
            fs.Position = 0x3C;
            int pe = br.ReadInt32();
            if (pe <= 0 || pe > fs.Length - 24) return false;
            fs.Position = pe;
            if (br.ReadUInt32() != 0x00004550) return false;     // "PE\0\0"
            br.ReadUInt16();                                      // machine
            int nSections = br.ReadUInt16();
            fs.Position = pe + 4 + 16;
            int optSize = br.ReadUInt16();
            int opt = pe + 4 + 20;
            fs.Position = opt;
            ushort magic = br.ReadUInt16();
            int dirs = magic == 0x20B ? opt + 112 : magic == 0x10B ? opt + 96 : -1;
            if (dirs < 0 || nSections <= 0 || nSections > 96) return false;
            var secVa = new int[nSections]; var secSize = new int[nSections]; var secRaw = new int[nSections];
            fs.Position = opt + optSize;
            for (int i = 0; i < nSections; i++)
            {
                br.ReadUInt64();                                  // name
                int virtualSize = br.ReadInt32();
                secVa[i] = br.ReadInt32();
                int rawSize = br.ReadInt32();
                secRaw[i] = br.ReadInt32();
                secSize[i] = Math.Max(virtualSize, rawSize);
                br.ReadBytes(16);                                 // relocations .. characteristics
            }
            int ToOffset(int rva)
            {
                for (int i = 0; i < nSections; i++)
                    if (rva >= secVa[i] && rva < secVa[i] + secSize[i]) return rva - secVa[i] + secRaw[i];
                return -1;
            }
            fs.Position = dirs + 14 * 8;                          // the CLR runtime header
            int corRva = br.ReadInt32();
            int corSize = br.ReadInt32();
            int cor = corSize == 0 ? -1 : ToOffset(corRva);
            if (cor < 0) return false;
            fs.Position = cor + 64;                               // ManagedNativeHeader
            int nativeRva = br.ReadInt32();
            int nativeSize = br.ReadInt32();
            if (nativeSize == 0) return false;
            int off = ToOffset(nativeRva);
            if (off < 0) return false;
            fs.Position = off;
            if (br.ReadUInt32() != 0x00525452) return false;   // "RTR\0"
            br.ReadUInt16(); br.ReadUInt16();                    // version
            br.ReadUInt32();                                     // flags
            uint n = br.ReadUInt32();
            if (n > 256) return false;
            for (uint i = 0; i < n; i++)
            {
                uint type = br.ReadUInt32();
                int rva = br.ReadInt32();
                int size = br.ReadInt32();
                if (type != ManifestAssemblyMvids) continue;
                if (size <= 0 || size % 16 != 0) return false;
                int blockOff = ToOffset(rva);
                if (blockOff < 0) return false;
                fs.Position = blockOff;
                var bytes = br.ReadBytes(size);
                if (bytes.Length != size) return false;
                var mine = typeof(R2rBubble).Module.ModuleVersionId;
                for (int k = 0; k < size; k += 16)
                    if (new Guid(bytes.AsSpan(k, 16)) == mine) return false;
                return true;
            }
            return false;
        }
        catch { return false; }
    }
}
#endif
