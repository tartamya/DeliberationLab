// =============================================================================
// Deliberation Lab.exe -- the installed app's launcher (see packaging/BUILD.md)
// -----------------------------------------------------------------------------
// Compiled by packaging/build_installer.R with the C# compiler that ships with
// the .NET Framework 4 in every Windows 10/11 (no SDK, no download).
//
//   Deliberation Lab.exe              start the app (or, if it already runs,
//                                     just open it in the browser again)
//   Deliberation Lab.exe --edit-keys  open app\.secrets\keys.txt in Notepad,
//                                     creating it from a blank template first
//
// It runs  R\bin\x64\Rscript.exe --vanilla launch.R  with no console window,
// shows a small "Starting..." window until the app's port answers, then opens
// the default browser and exits. The app stops itself once the last browser
// tab has been closed for a while (R/desktop.R). Output: run\launch.log.
// =============================================================================
using System;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Net.Sockets;
using System.Windows.Forms;

[assembly: System.Reflection.AssemblyTitle("Deliberation Lab")]
[assembly: System.Reflection.AssemblyProduct("Deliberation Lab")]

static class Launcher
{
    static string Root { get { return AppDomain.CurrentDomain.BaseDirectory; } }
    static string RunDir { get { return Path.Combine(Root, "run"); } }
    static string PortFile { get { return Path.Combine(RunDir, "port.txt"); } }
    static string LogFile { get { return Path.Combine(RunDir, "launch.log"); } }

    [STAThread]
    static int Main(string[] args)
    {
        Application.EnableVisualStyles();
        if (args.Length > 0 && args[0] == "--edit-keys") return EditKeys();

        int running = RunningPort();
        if (running > 0) { OpenBrowser(running); return 0; }

        string rscript = Path.Combine(Root, @"R\bin\x64\Rscript.exe");
        string script = Path.Combine(Root, "launch.R");
        if (!File.Exists(rscript) || !File.Exists(script)) {
            Fail("The bundled R was not found:\n" + rscript + "\n\nPlease reinstall Deliberation Lab.");
            return 1;
        }
        try { if (File.Exists(PortFile)) File.Delete(PortFile); } catch { }

        var psi = new ProcessStartInfo(rscript, "--vanilla \"" + script + "\"");
        psi.WorkingDirectory = Root;
        psi.UseShellExecute = false;
        psi.CreateNoWindow = true;
        psi.WindowStyle = ProcessWindowStyle.Hidden;
        Process r;
        try { r = Process.Start(psi); }
        catch (Exception e) { Fail("Could not start R: " + e.Message); return 1; }

        var splash = new Splash(r);
        Application.Run(splash);
        return splash.Ok ? 0 : 1;
    }

    // The port of an instance that is already running, or 0.
    static int RunningPort()
    {
        try {
            if (!File.Exists(PortFile)) return 0;
            int p;
            if (!int.TryParse(File.ReadAllText(PortFile).Trim(), out p)) return 0;
            return PortAnswers(p) ? p : 0;
        } catch { return 0; }
    }

    public static bool PortAnswers(int port)
    {
        try {
            using (var c = new TcpClient()) {
                var ar = c.BeginConnect("127.0.0.1", port, null, null);
                bool ok = ar.AsyncWaitHandle.WaitOne(400) && c.Connected;
                if (ok) c.EndConnect(ar);
                return ok;
            }
        } catch { return false; }
    }

    public static int PortFromFile()
    {
        try { int p; return File.Exists(PortFile) && int.TryParse(File.ReadAllText(PortFile).Trim(), out p) ? p : 0; }
        catch { return 0; }
    }

    public static void OpenBrowser(int port)
    {
        try { Process.Start("http://127.0.0.1:" + port + "/"); }
        catch (Exception e) { Fail("Open http://127.0.0.1:" + port + "/ in your browser.\n(" + e.Message + ")"); }
    }

    public static string LogTail()
    {
        try {
            string[] lines = File.ReadAllLines(LogFile);
            int from = Math.Max(0, lines.Length - 12);
            return string.Join("\n", lines, from, lines.Length - from);
        } catch { return "(no log)"; }
    }

    public static void Fail(string msg)
    {
        MessageBox.Show(msg, "Deliberation Lab", MessageBoxButtons.OK, MessageBoxIcon.Error);
    }

    // Keys stay on this machine, in the app folder, never inside the program files
    // the installer writes: an update or reinstall leaves them alone.
    static int EditKeys()
    {
        string dir = Path.Combine(Root, @"app\.secrets");
        string f = Path.Combine(dir, "keys.txt");
        try {
            Directory.CreateDirectory(dir);
            if (!File.Exists(f)) File.WriteAllText(f, string.Join("\r\n", new string[] {
                "# Deliberation Lab API keys -- one line per provider:  name=key",
                "# Remove the # in front of a line and paste your key after the = sign.",
                "# Save this file; the app picks up changes while it runs.",
                "# Keys stay on this computer. Never share this file.",
                "#",
                "# openai=", "# claude=", "# grok=", "# sarvam=", "# gemini=", "# celeris=",
                "# deepseek=", "# mistral=", "# glm=", "# perplexity=",
                "#", "# Optional, for the claim judge's scholarly look-ups:",
                "# openalex=", "# semantic_scholar=", "" }));
            Process.Start("notepad.exe", "\"" + f + "\"");
            return 0;
        } catch (Exception e) { Fail("Could not open " + f + ":\n" + e.Message); return 1; }
    }
}

class Splash : Form
{
    readonly Process r;
    readonly Timer timer = new Timer();
    readonly DateTime started = DateTime.Now;
    public bool Ok;

    public Splash(Process r)
    {
        this.r = r;
        Text = "Deliberation Lab";
        FormBorderStyle = FormBorderStyle.FixedDialog;
        MaximizeBox = false; MinimizeBox = true;
        StartPosition = FormStartPosition.CenterScreen;
        ClientSize = new Size(380, 110);
        try { Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { }
        var label = new Label();
        label.Text = "Starting Deliberation Lab...\nYour browser will open in a few seconds.";
        label.SetBounds(20, 16, 340, 40);
        var bar = new ProgressBar();
        bar.Style = ProgressBarStyle.Marquee; bar.MarqueeAnimationSpeed = 30;
        bar.SetBounds(20, 66, 340, 18);
        Controls.Add(label); Controls.Add(bar);
        timer.Interval = 500;
        timer.Tick += Tick;
        timer.Start();
    }

    void Tick(object sender, EventArgs e)
    {
        if (r.HasExited) {
            timer.Stop();
            Launcher.Fail("Deliberation Lab stopped while starting.\n\nLast lines of run\\launch.log:\n\n" + Launcher.LogTail());
            Close(); return;
        }
        int port = Launcher.PortFromFile();
        if (port > 0 && Launcher.PortAnswers(port)) {
            timer.Stop(); Ok = true;
            Launcher.OpenBrowser(port);
            Close(); return;
        }
        if ((DateTime.Now - started).TotalSeconds > 180) {
            timer.Stop();
            Launcher.Fail("Deliberation Lab is taking unusually long to start.\n\nLast lines of run\\launch.log:\n\n" + Launcher.LogTail());
            Close();
        }
    }
}
