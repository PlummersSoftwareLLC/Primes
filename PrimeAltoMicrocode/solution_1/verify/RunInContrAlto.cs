// Turns on the Alto II of ContrAlto 2, which is used as it is, without its window.
//
// Usage: RunInContrAlto sieve <ROM folder> <file for the memory>    runs the sieve until it says that it has finished
//        RunInContrAlto type <ROM folder> <disk> <text>             starts the disk, types the text and a Return, and saves the disk

using Contralto;
using Contralto.CPU;
using Contralto.Display;
using Contralto.IO;

const int Finished = 0x200;  // 1000 octal
const int PassCount = 0x201;
const int AllOnes = 0xffff;
const int MemoryWords = 0xfe00;
const long MostCycles = 60_000_000;
const long ExecutiveIsReady = 60_000_000;
const long CommandIsDone = 400_000_000;
const int KeyCycles = 200_000;

StartupOptions.RomPath = args[1];
var alto = new AltoSystem(new Configuration
{
    SystemType = SystemType.OneKRom,
    Drive0Image = args[0] == "type" ? args[2] : null,
    ThrottleSpeed = false,
    HostPacketInterfaceType = PacketInterfaceType.None,
});
alto.AttachDisplay(new NoDisplay());
alto.Reset();
long cycles = 0;

if (args[0] == "sieve")
{
    while (Word(Finished) != AllOnes && cycles < MostCycles) Run(1);
    Console.WriteLine($"ContrAlto 2: {Word(PassCount)} passes, {cycles} cycles");
    using var memory = new BinaryWriter(File.Create(args[2]));
    for (int address = 0; address < MemoryWords; address++) memory.Write(Word(address));
}
else
{
    Run(ExecutiveIsReady);
    foreach (char character in args[3]) Type(character);
    Press(AltoKey.Return);
    Run(CommandIsDone - cycles);
    alto.UnloadDiabloDrive(0, true);
}

ushort Word(int address) => alto.Memory.Read(address, TaskType.Emulator, false);

void Run(long count)
{
    for (long each = 0; each < count; each++) alto.SingleStep();
    cycles += count;
}

void Type(char character) => Press(character switch
{
    ' ' => AltoKey.Space,
    '.' => AltoKey.Period,
    _ => Enum.Parse<AltoKey>(character.ToString().ToUpperInvariant()),
});

void Press(AltoKey key)
{
    alto.Keyboard.KeyDown(key);
    Run(KeyCycles);
    alto.Keyboard.KeyUp(key);
    Run(KeyCycles);
}

// ContrAlto stops its display tasks when nothing is attached to show what they draw.
class NoDisplay : IAltoDisplay
{
    public void DrawDisplayWord(int scanline, int wordOffset, ushort dataWord, bool lowRes) { }

    public void DrawCursorWord(int scanline, int xOffset, bool whiteOnBlack, ushort cursorWord) { }

    public void Render() { }
}
