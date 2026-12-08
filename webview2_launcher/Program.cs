using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Sockets;
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using System.Threading;
using System.Threading.Tasks;
using System.Windows.Forms;
using Microsoft.Web.WebView2.Core;
using Microsoft.Web.WebView2.WinForms;

namespace JSDMStudioLauncher
{


internal static class Program
{
    private static Process? rProcess;
    private static int Port = 0;
    private static readonly string Host = "127.0.0.1";
    private static string? globalLogFile;

    [STAThread]
    static void Main(string[] args)
    {
        if (args.Length == 1 && args[0] == "--runtime-check")
        {
            Environment.ExitCode = Environment.Version.Major == 10 &&
                typeof(Form).Assembly.GetName().Version?.Major == 10 ? 0 : 1;
            return;
        }
        // High-DPI clarity fix: prevent Windows from bitmap-scaling the whole app.
        // This makes text and the embedded WebView2 much sharper on 125%/150%/175% displays.
        Application.SetHighDpiMode(HighDpiMode.PerMonitorV2);
        Application.EnableVisualStyles();
        Application.SetCompatibleTextRenderingDefault(false);

        Application.ThreadException += (sender, e) =>
        {
            WriteLog("UI exception: " + e.Exception.ToString());
            MessageBox.Show(e.Exception.ToString(), "JSDM Studio UI error", MessageBoxButtons.OK, MessageBoxIcon.Error);
        };

        AppDomain.CurrentDomain.UnhandledException += (sender, e) =>
        {
            WriteLog("Unhandled exception: " + (e.ExceptionObject?.ToString() ?? "unknown"));
        };

        try
        {
            string appDir = FindAppDirectory();
            Directory.SetCurrentDirectory(appDir);

            string diagnosticsDir = Path.Combine(appDir, "diagnostics");
            Directory.CreateDirectory(diagnosticsDir);
            globalLogFile = Path.Combine(diagnosticsDir, "startup_log.txt");
            WriteLog("Launcher started");
            WriteLog("App directory: " + appDir);

            if (UsesPrivateR(appDir) && !PrivateSetupPassed(appDir))
            {
                MessageBox.Show("Offline setup has not passed preflight. Run the full installer again and check the diagnostics folder.",
                    "Installation incomplete", MessageBoxButtons.OK, MessageBoxIcon.Error);
                return;
            }

            try
            {
                CoreWebView2Environment.GetAvailableBrowserVersionString();
            }
            catch (Exception ex)
            {
                WriteLog("WebView2 unavailable: " + ex.Message);
                StartBrowserMode(appDir);
                return;
            }

            Port = FindFreePort();
            WriteLog("Selected free port: " + Port);

            string? rscript = FindRscript(appDir);
            if (rscript == null)
            {
                MessageBox.Show(
                    "A usable R runtime could not be found. Run the full offline installer, or check diagnostics\\startup_log.txt.",
                    "R was not found",
                    MessageBoxButtons.OK,
                    MessageBoxIcon.Error);
                return;
            }

            WriteLog("Rscript: " + rscript);

            string backendScript = Path.Combine(appDir, "run_shiny_backend.R");
            if (!File.Exists(backendScript))
            {
                MessageBox.Show($"Cannot find backend script:\n{backendScript}", "Missing file", MessageBoxButtons.OK, MessageBoxIcon.Error);
                return;
            }

            StartRBackend(rscript, backendScript, appDir);

            bool ready = WaitForPort(Host, Port, TimeSpan.FromMinutes(2));
            if (!ready)
            {
                string msg =
                    "R/Shiny did not start. Check the startup log, or launch Browser Mode to see the backend error directly. " +
                    "If dependencies are missing, use the full offline installer.\n\n" +
                    $"Log file:\n{globalLogFile}";
                MessageBox.Show(msg, "Shiny backend did not start", MessageBoxButtons.OK, MessageBoxIcon.Error);
                TryKillR();
                return;
            }

            WriteLog("Shiny backend is ready. Opening WebView2 window.");
            Application.Run(new MainWindow($"http://{Host}:{Port}", appDir, globalLogFile));
        }
        catch (Exception ex)
        {
            WriteLog("Launcher fatal error: " + ex.ToString());
            MessageBox.Show(ex.ToString(), "JSDM Studio Launcher Error", MessageBoxButtons.OK, MessageBoxIcon.Error);
            TryKillR();
        }
    }

    private static int FindFreePort()
    {
        // Ask Windows for a free ephemeral port. This avoids fixed-port conflicts such as 3838 already in use.
        var listener = new TcpListener(IPAddress.Loopback, 0);
        listener.Start();
        int port = ((IPEndPoint)listener.LocalEndpoint).Port;
        listener.Stop();
        Thread.Sleep(100);
        return port;
    }

    public static void WriteLog(string text)
    {
        try
        {
            string log = globalLogFile ?? Path.Combine(AppContext.BaseDirectory, "diagnostics", "startup_log.txt");
            Directory.CreateDirectory(Path.GetDirectoryName(log)!);
            File.AppendAllText(log, $"{DateTime.Now:yyyy-MM-dd HH:mm:ss} - {text}\n", Encoding.UTF8);
        }
        catch { }
    }

    private static string FindAppDirectory()
    {
        string baseDir = AppContext.BaseDirectory;
        if (File.Exists(Path.Combine(baseDir, "app.R"))) return baseDir;

        DirectoryInfo? dir = new DirectoryInfo(baseDir);
        for (int i = 0; i < 8 && dir != null; i++, dir = dir.Parent)
        {
            if (File.Exists(Path.Combine(dir.FullName, "app.R"))) return dir.FullName;
        }

        return baseDir;
    }

    private static bool UsesPrivateR(string appDir) =>
        Directory.Exists(Path.Combine(appDir, "runtimes", "R-4.5.3"));

    private static bool PrivateSetupPassed(string appDir)
    {
        var marker = Path.Combine(appDir, "diagnostics", "OFFLINE_PREREQUISITES_COMPLETE.txt");
        if (!File.Exists(marker)) return false;
        var status = File.ReadAllLines(marker);
        return status.Contains("preflight=passed") && status.Contains("runtime_layout=app_local_044");
    }

    private static string? FindRscript(string appDir)
    {
        if (UsesPrivateR(appDir))
        {
            var path = Path.Combine(appDir, "runtimes", "R-4.5.3", "bin", "x64", "Rscript.exe");
            return IsUsableRscript(path) ? path : null;
        }
        if (File.Exists(Path.Combine(appDir, "runtimes", "python310", "python.exe")) ||
            File.Exists(Path.Combine(appDir, "runtimes", "hmschpc-python310", "Scripts", "python.exe")))
        {
            var configured = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles),
                "R", "R-4.5.3", "bin", "x64", "Rscript.exe");
            if (File.Exists(configured) && IsUsableRscript(configured)) return configured;
        }

        var candidates = new List<(string Path, Version Version, int Priority)>();

        foreach (var root in new[]
        {
            Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles), "R"),
            Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ProgramFilesX86), "R"),
            Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "Programs", "R")
        })
        {
            try
            {
                if (!Directory.Exists(root)) continue;
                foreach (var dir in Directory.GetDirectories(root, "R-*"))
                {
                    string candidate = Path.Combine(dir, "bin", "Rscript.exe");
                    if (File.Exists(candidate))
                    {
                        candidates.Add((candidate, ParseRVersion(Path.GetFileName(dir)), 1));
                    }
                }
            }
            catch { }
        }

        string? pathEnv = Environment.GetEnvironmentVariable("PATH");
        if (!string.IsNullOrWhiteSpace(pathEnv))
        {
            foreach (var p in pathEnv.Split(Path.PathSeparator))
            {
                try
                {
                    string candidate = Path.Combine(p.Trim(), "Rscript.exe");
                    if (File.Exists(candidate))
                    {
                        candidates.Add((candidate, new Version(0, 0, 0), 2));
                    }
                }
                catch { }
            }
        }

        foreach (var item in candidates.OrderBy(x => x.Priority).ThenByDescending(x => x.Version))
        {
            if (IsUsableRscript(item.Path)) return item.Path;
        }

        return null;
    }

    private static Version ParseRVersion(string folder)
    {
        var m = Regex.Match(folder, @"R-(\d+)\.(\d+)\.?(\d+)?");
        if (!m.Success) return new Version(0, 0, 0);
        int major = int.Parse(m.Groups[1].Value);
        int minor = int.Parse(m.Groups[2].Value);
        int patch = m.Groups[3].Success ? int.Parse(m.Groups[3].Value) : 0;
        return new Version(major, minor, patch);
    }

    private static void NeutralizeUnixLocale(ProcessStartInfo psi)
    {
        string[] keys = { "LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_TIME", "LANG", "LANGUAGE" };
        foreach (string key in keys)
        {
            psi.EnvironmentVariables[key] = "";
        }
    }

    private static bool IsUsableRscript(string path)
    {
        try
        {
            var psi = new ProcessStartInfo
            {
                FileName = path,
                Arguments = "--version",
                UseShellExecute = false,
                CreateNoWindow = true,
                RedirectStandardError = true,
                RedirectStandardOutput = true
            };
            NeutralizeUnixLocale(psi);
            using var p = Process.Start(psi);
            if (p == null) return false;
            if (!p.WaitForExit(8000))
            {
                p.Kill();
                return false;
            }
            return p.ExitCode == 0;
        }
        catch
        {
            return false;
        }
    }

    private static void StartRBackend(string rscript, string backendScript, string appDir)
    {
        var psi = new ProcessStartInfo
        {
            FileName = rscript,
            WorkingDirectory = appDir,
            UseShellExecute = false,
            CreateNoWindow = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true
        };
        NeutralizeUnixLocale(psi);
        psi.ArgumentList.Add("--vanilla");
        psi.ArgumentList.Add(backendScript);
        psi.ArgumentList.Add(Port.ToString());
        psi.Environment.Remove("R_HOME");
        if (UsesPrivateR(appDir))
        {
            psi.Environment.Remove("R_LIBS");
            psi.Environment["R_LIBS_USER"] = "NULL";
            psi.Environment["R_LIBS_SITE"] = "NULL";
            psi.Environment["JAGS_HOME"] = Path.Combine(appDir, "runtimes", "JAGS-4.3.2");
        }

        rProcess = new Process { StartInfo = psi, EnableRaisingEvents = true };

        rProcess.OutputDataReceived += (_, e) =>
        {
            if (e.Data != null) WriteLog("R OUT: " + e.Data);
        };
        rProcess.ErrorDataReceived += (_, e) =>
        {
            if (e.Data != null) WriteLog("R ERR: " + e.Data);
        };
        rProcess.Exited += (_, e) =>
        {
            try
            {
                WriteLog("R backend exited. ExitCode=" + rProcess?.ExitCode);
            }
            catch
            {
                WriteLog("R backend exited.");
            }
        };

        WriteLog("Starting R backend on port " + Port);
        rProcess.Start();
        rProcess.BeginOutputReadLine();
        rProcess.BeginErrorReadLine();
    }

    private static bool WaitForPort(string host, int port, TimeSpan timeout)
    {
        DateTime end = DateTime.Now.Add(timeout);
        while (DateTime.Now < end)
        {
            if (!IsRRunning())
            {
                WriteLog("R process exited before port became ready.");
                return false;
            }

            try
            {
                using var client = new TcpClient();
                var result = client.BeginConnect(host, port, null, null);
                bool success = result.AsyncWaitHandle.WaitOne(TimeSpan.FromMilliseconds(700));
                if (success && client.Connected) return true;
            }
            catch { }

            Application.DoEvents();
            Thread.Sleep(500);
        }
        return false;
    }

    public static bool IsRRunning()
    {
        try
        {
            return rProcess != null && !rProcess.HasExited;
        }
        catch
        {
            return false;
        }
    }

    public static void TryKillR()
    {
        try
        {
            if (rProcess != null && !rProcess.HasExited) rProcess.Kill(true);
        }
        catch { }
    }

    internal static void StartBrowserMode(string appDir)
    {
        try
        {
            Process.Start(new ProcessStartInfo
            {
                FileName = Path.Combine(appDir, "Launch_in_default_browser.bat"),
                WorkingDirectory = appDir,
                UseShellExecute = true
            });
        }
        catch (Exception ex)
        {
            WriteLog("Browser fallback failed: " + ex.Message);
            MessageBox.Show("Could not start Browser Mode. Check diagnostics\\startup_log.txt.",
                "JSDM Studio", MessageBoxButtons.OK, MessageBoxIcon.Error);
        }
    }
}

public class MainWindow : Form
{
    private const string Repository = "https://github.com/gujiqi/JSDM_Studio";
    private static readonly HttpClient ReleaseClient = new() { Timeout = TimeSpan.FromSeconds(10) };
    private static readonly Version InstalledVersion = typeof(MainWindow).Assembly.GetName().Version!;
    private readonly CancellationTokenSource windowLifetime = new();
    private readonly WebView2 webView = new();
    private readonly string url;
    private readonly string appDirectory;
    private readonly string logFile;
    private readonly System.Windows.Forms.Timer backendTimer = new();
    private readonly Dictionary<ToolStripItem, string> nativeMenuLabels = new();

    public MainWindow(string url, string appDirectory, string logFile)
    {
        this.url = url;
        this.appDirectory = appDirectory;
        this.logFile = logFile;

        Text = "JSDM Studio";
        Icon = System.Drawing.Icon.ExtractAssociatedIcon(Application.ExecutablePath);
        Width = 1500;
        Height = 950;
        MinimumSize = new Size(760, 520);
        StartPosition = FormStartPosition.CenterScreen;
        AutoScaleMode = AutoScaleMode.Dpi;
        Font = new Font("Microsoft YaHei UI", 9F, FontStyle.Regular, GraphicsUnit.Point);

        var menu = new MenuStrip();
        var file = new ToolStripMenuItem("&File");
        file.DropDownItems.Add(NavigationItem("Project", "Project"));
        file.DropDownItems.Add(new ToolStripMenuItem("Open example files", null, (_, _) => OpenFolder("examples")));
        file.DropDownItems.Add(new ToolStripMenuItem("Open results folder", null, (_, _) => OpenFolder("output")));
        file.DropDownItems.Add(new ToolStripSeparator());
        file.DropDownItems.Add(new ToolStripMenuItem("Open separate browser session", null, (_, _) => OpenLocation(url)));
        file.DropDownItems.Add(new ToolStripSeparator());
        file.DropDownItems.Add(new ToolStripMenuItem("Exit", null, (_, _) => Close()));

        var analysis = new ToolStripMenuItem("&Analysis");
        analysis.DropDownItems.Add(NavigationItem("Engine Guide", "Engine Guide"));
        var workflows = new ToolStripMenuItem("Model workflows");
        foreach (var engine in new[] { "Hmsc", "Hmsc-HPC", "jSDM", "GJAM", "spOccupancy", "sjSDM", "boral" })
        {
            workflows.DropDownItems.Add(NavigationItem(engine, engine == "sjSDM" ? "s-jSDM Workflow" : engine + " Workflow"));
        }
        analysis.DropDownItems.Add(workflows);
        analysis.DropDownItems.Add(NavigationItem("Universal Benchmark", "Universal Benchmark"));
        analysis.DropDownItems.Add(NavigationItem("Compare Models", "Compare Models"));

        var view = new ToolStripMenuItem("&View");
        view.DropDownItems.Add(NavigationItem("Home", "Home"));
        view.DropDownItems.Add(new ToolStripMenuItem("Reload workspace...", null, (_, _) => SafeReload()));
        view.DropDownItems.Add(new ToolStripMenuItem("Zoom in", null, (_, _) => SetZoom(webView.ZoomFactor + .1)));
        view.DropDownItems.Add(new ToolStripMenuItem("Zoom out", null, (_, _) => SetZoom(webView.ZoomFactor - .1)));
        view.DropDownItems.Add(new ToolStripMenuItem("Reset zoom", null, (_, _) => SetZoom(1)));
        view.DropDownItems.Add(new ToolStripMenuItem("Settings", null, async (_, _) =>
        {
            if (webView.CoreWebView2 != null)
                await webView.ExecuteScriptAsync("window.studioOpenSettings?.()");
        }));

        var help = new ToolStripMenuItem("&Help");
        help.DropDownItems.Add(NavigationItem("Manuals and examples", "Guides"));
        help.DropDownItems.Add(new ToolStripMenuItem("Open startup log", null, (_, _) => OpenLog()));
        var update = new ToolStripMenuItem("Check for updates...");
        update.Click += async (_, _) => await CheckForUpdates(update);
        help.DropDownItems.Add(update);
        help.DropDownItems.Add(new ToolStripMenuItem("Release notes", null, (_, _) => OpenLocation(Repository + "/releases")));
        help.DropDownItems.Add(new ToolStripMenuItem("Send feedback...", null, (_, _) =>
        {
            if (MessageBox.Show(this, "The GitHub feedback form is public. Do not include private data or logs.\n\nOpen the form?",
                "Feedback", MessageBoxButtons.YesNo, MessageBoxIcon.Information) == DialogResult.Yes)
                OpenLocation(Repository + "/issues/new");
        }));
        help.DropDownItems.Add(new ToolStripSeparator());
        help.DropDownItems.Add(new ToolStripMenuItem("About JSDM Studio", null, (_, _) =>
            MessageBox.Show(this, $"JSDM Studio {InstalledVersion.ToString(3)}\nLocal modelling workbench for Windows", "About",
                MessageBoxButtons.OK, MessageBoxIcon.Information)));

        menu.Items.Add(file);
        menu.Items.Add(analysis);
        menu.Items.Add(view);
        menu.Items.Add(help);
        RecordMenuLabels(menu.Items);
        MainMenuStrip = menu;
        Controls.Add(menu);
        menu.Dock = DockStyle.Top;

        webView.Dock = DockStyle.Fill;
        Controls.Add(webView);
        webView.BringToFront();

        backendTimer.Interval = 3000;
        backendTimer.Tick += (_, _) =>
        {
            if (!Program.IsRRunning())
            {
                backendTimer.Stop();
                Program.WriteLog("Backend monitor detected that R is no longer running.");
                MessageBox.Show(
                    "The R/Shiny backend has stopped.\n\nPlease open startup_log.txt to see the error.\nYou can also try Launch_in_default_browser.bat as fallback.",
                    "R backend stopped",
                    MessageBoxButtons.OK,
                    MessageBoxIcon.Warning);
            }
        };
    }

    private void RecordMenuLabels(ToolStripItemCollection items)
    {
        foreach (ToolStripItem item in items)
        {
            if (item is not ToolStripMenuItem entry) continue;
            nativeMenuLabels.Add(entry, entry.Text ?? string.Empty);
            RecordMenuLabels(entry.DropDownItems);
        }
    }

    private void ApplyInterfaceLanguage(object? sender, CoreWebView2WebMessageReceivedEventArgs message)
    {
        if (!Uri.TryCreate(message.Source, UriKind.Absolute, out var source) ||
            source.GetLeftPart(UriPartial.Authority) != url) return;
        try
        {
            var json = message.WebMessageAsJson;
            if (json.Length > 16_384) return;
            using var doc = JsonDocument.Parse(json);
            var root = doc.RootElement;
            if (root.ValueKind != JsonValueKind.Object ||
                !root.TryGetProperty("type", out var type) || type.ValueKind != JsonValueKind.String ||
                type.GetString() != "studio.locale" ||
                !root.TryGetProperty("labels", out var labels) || labels.ValueKind != JsonValueKind.Object) return;

            foreach (var pair in nativeMenuLabels)
            {
                var key = pair.Value.Replace("&", "");
                if (labels.TryGetProperty(key, out var label) && label.ValueKind == JsonValueKind.String)
                {
                    var text = label.GetString();
                    if (text != null && text.Length > 0 && text.Length <= 160 && !text.Any(char.IsControl))
                        pair.Key.Text = text == key ? pair.Value : text.Replace("&", "&&");
                }
            }
            if (root.TryGetProperty("locale", out var locale) && locale.ValueKind == JsonValueKind.String)
                MainMenuStrip!.RightToLeft = locale.GetString() == "ar" ? RightToLeft.Yes : RightToLeft.No;
        }
        catch (JsonException)
        {
            // Ignore messages not belonging to the Studio UI.
        }
    }

    protected override async void OnLoad(EventArgs e)
    {
        base.OnLoad(e);

        try
        {
            var profile = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData),
                "JSDMStudio", "WebView2");
            var environment = await CoreWebView2Environment.CreateAsync(userDataFolder: profile);
            await webView.EnsureCoreWebView2Async(environment);
            webView.CoreWebView2.WebMessageReceived += ApplyInterfaceLanguage;
            webView.CoreWebView2.NewWindowRequested += (_, ev) =>
            {
                ev.Handled = true;
                if (Uri.TryCreate(ev.Uri, UriKind.Absolute, out var link) && link.Scheme == Uri.UriSchemeHttps)
                    OpenLocation(link.AbsoluteUri);
            };
            webView.CoreWebView2.NavigationStarting += (_, ev) =>
            {
                if (!Uri.TryCreate(ev.Uri, UriKind.Absolute, out var link) ||
                    link.GetLeftPart(UriPartial.Authority) != url)
                    ev.Cancel = true;
            };
            webView.ZoomFactor = 1.0;

            webView.CoreWebView2.ProcessFailed += (_, ev) =>
            {
                Program.WriteLog("WebView2 process failed: " + ev.ProcessFailedKind.ToString());
                MessageBox.Show(
                    "WebView2 rendering process failed.\n\nPlease reopen JSDM Studio.\nIf it keeps happening, use Launch_in_default_browser.bat as fallback.",
                    "WebView2 process failed",
                    MessageBoxButtons.OK,
                    MessageBoxIcon.Error);
            };

            webView.CoreWebView2.NavigationCompleted += (_, ev) =>
            {
                if (!ev.IsSuccess)
                {
                    Program.WriteLog("Navigation failed. Error=" + ev.WebErrorStatus.ToString());
                }
            };

            Program.WriteLog("Navigating WebView2 to " + url);
            webView.CoreWebView2.Navigate(url);
            backendTimer.Start();
        }
        catch (Exception ex)
        {
            Program.WriteLog("WebView2 startup error: " + ex.ToString());
            Program.TryKillR();
            Program.StartBrowserMode(appDirectory);
            Close();
        }
    }

    private void SafeReload()
    {
        try
        {
            if (webView.CoreWebView2 != null &&
                MessageBox.Show(this, "Reloading clears the current session's unsaved uploads and settings.\n\nReload?",
                    "Reload workspace", MessageBoxButtons.YesNo, MessageBoxIcon.Warning) == DialogResult.Yes)
                webView.Reload();
        }
        catch (Exception ex)
        {
            Program.WriteLog("Reload error: " + ex.ToString());
        }
    }

    private ToolStripMenuItem NavigationItem(string label, string target)
    {
        return new ToolStripMenuItem(label, null, async (_, _) =>
        {
            if (webView.CoreWebView2 != null)
                await webView.CoreWebView2.ExecuteScriptAsync($"window.studioNavigate?.({JsonSerializer.Serialize(target)})");
        });
    }

    private void SetZoom(double scale)
    {
        if (webView.CoreWebView2 != null) webView.ZoomFactor = Math.Clamp(scale, .6, 2);
    }

    private void OpenFolder(string name)
    {
        var folder = Path.Combine(appDirectory, name);
        if (Directory.Exists(folder)) OpenLocation(folder);
        else MessageBox.Show(this, $"The {name} folder is not available yet.", "JSDM Studio", MessageBoxButtons.OK, MessageBoxIcon.Information);
    }

    private void OpenLocation(string location)
    {
        try { Process.Start(new ProcessStartInfo { FileName = location, UseShellExecute = true }); }
        catch (Exception ex) { MessageBox.Show(this, ex.Message, "Could not open location", MessageBoxButtons.OK, MessageBoxIcon.Error); }
    }

    private async Task CheckForUpdates(ToolStripMenuItem item)
    {
        item.Enabled = false;
        var cancellation = windowLifetime.Token;
        try
        {
            using var request = new HttpRequestMessage(HttpMethod.Get, "https://api.github.com/repos/gujiqi/JSDM_Studio/releases/latest");
            request.Headers.UserAgent.ParseAdd($"JSDMStudio/{InstalledVersion.ToString(3)}");
            request.Headers.Accept.ParseAdd("application/vnd.github+json");
            using var response = await ReleaseClient.SendAsync(request, cancellation);
            response.EnsureSuccessStatusCode();
            using var release = JsonDocument.Parse(await response.Content.ReadAsStringAsync(cancellation));
            if (cancellation.IsCancellationRequested) return;
            var tag = release.RootElement.GetProperty("tag_name").GetString() ?? "";
            // Published edition tags can append "-full-offline" to the application version.
            var match = Regex.Match(tag, @"^v?(\d+\.\d+\.\d+)(?:-full-offline)?$");
            var installed = new Version(InstalledVersion.ToString(3));
            if (!match.Success || !Version.TryParse(match.Groups[1].Value, out var latest))
            {
                if (MessageBox.Show(this, $"Published release: {tag}.\n\nOpen the release list to verify its version?",
                    "Updates", MessageBoxButtons.YesNo, MessageBoxIcon.Information) == DialogResult.Yes)
                    OpenLocation(Repository + "/releases");
            }
            else if (latest > installed)
            {
                if (MessageBox.Show(this, $"Installed: {installed}\nAvailable: {latest}\n\nOpen the release page?",
                    "Update available", MessageBoxButtons.YesNo, MessageBoxIcon.Information) == DialogResult.Yes)
                    OpenLocation(Repository + "/releases/tag/" + Uri.EscapeDataString(tag));
            }
            else
                MessageBox.Show(this, $"Installed: {installed}\nLatest published: {latest}\n\nNo newer published release.",
                    "Updates", MessageBoxButtons.OK, MessageBoxIcon.Information);
        }
        catch (Exception) when (cancellation.IsCancellationRequested) { }
        catch (Exception ex)
        {
            Program.WriteLog("Update check failed: " + ex.Message);
            MessageBox.Show(this, "GitHub could not be reached or did not return a published release. Try Release notes when online.",
                "Update check unavailable", MessageBoxButtons.OK, MessageBoxIcon.Information);
        }
        finally { if (!IsDisposed) item.Enabled = true; }
    }

    protected override void OnFormClosed(FormClosedEventArgs e)
    {
        windowLifetime.Cancel();
        windowLifetime.Dispose();
        backendTimer.Stop();
        base.OnFormClosed(e);
        Program.TryKillR();
    }

    private void OpenLog()
    {
        try
        {
            if (File.Exists(logFile))
            {
                Process.Start(new ProcessStartInfo { FileName = logFile, UseShellExecute = true });
            }
            else
            {
                MessageBox.Show("startup_log.txt not found yet.", "Log", MessageBoxButtons.OK, MessageBoxIcon.Information);
            }
        }
        catch (Exception ex)
        {
            MessageBox.Show(ex.Message, "Could not open log", MessageBoxButtons.OK, MessageBoxIcon.Error);
        }
    }
}

}
