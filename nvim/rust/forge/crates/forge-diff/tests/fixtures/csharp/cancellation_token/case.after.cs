using System.IO;
using System.Threading;
using System.Threading.Tasks;

class Mirror
{
    public async Task CopyAsync(string path, string log, CancellationToken token)
    {
        var text = await File.ReadAllTextAsync(path, token);
        await File.AppendAllTextAsync(log, text, token);
    }
}
