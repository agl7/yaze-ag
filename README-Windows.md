# YAZE-AG as a native Windows program

This describes how to build yaze-ag on Windows with Visual Studio. Cygwin is
not needed, neither to build it nor to run it.

## Requirements

- Windows 10 or later, 64-bit
- Visual Studio with the workload **Desktop development with C++**. The free
  Community edition is enough. It includes the compiler (`cl`) and Microsoft's
  make utility (`nmake`).
- About 200 MB of free disk space for the CP/M disk images

The port was developed with Visual Studio Community 2026 on Windows 11 (x64).
32-bit and ARM64 builds have not been tested.

## Building

1. Open **x64 Native Tools Command Prompt for VS** from the Start menu.
2. Change to the source directory and run `nmake`:

   ```bat
   cd /d C:\path\to\yaze-ag
   nmake /f Makefile.win
   ```

This builds the programs and, if there are no `*.ydsk` files yet, creates the
CP/M disk images from the directory `disks`.

| Program        | Purpose                                            |
|----------------|----------------------------------------------------|
| `yaze_bin.exe` | the emulator                                       |
| `cdm.exe`      | CP/M disk manager, copies files to and from images |
| `keytest.exe`  | shows key codes and tests key translation tables   |
| `crc32.exe`    | prints CRC32 checksums of files and directories    |

### Building from another terminal

`nmake` is not in the normal `PATH`. If you get "nmake is not recognized", you
are not in a Visual Studio prompt. Run `vcvars64.bat` first; adjust the path to
your version and edition of Visual Studio.

In cmd:

```bat
"C:\Program Files\Microsoft Visual Studio\18\Community\VC\Auxiliary\Build\vcvars64.bat"
nmake /f Makefile.win
```

In PowerShell both have to run in the same cmd process:

```powershell
cmd /c '"C:\Program Files\Microsoft Visual Studio\18\Community\VC\Auxiliary\Build\vcvars64.bat" && nmake /f Makefile.win'
```

A message that `vswhere.exe` was not found can be ignored.

### Make targets

Use them like this: `nmake /f Makefile.win clean`

| Target      | What it does                                                   |
|-------------|----------------------------------------------------------------|
| `all`       | default: the programs, and the disk images if there are none   |
| `build`     | only the programs                                              |
| `genydsks`  | recreates all disk images, messages go to `genydsks.log`       |
| `clean`     | deletes the programs and object files, keeps the disk images   |
| `distclean` | like `clean`, but deletes the disk images too                  |

**Warning:** `genydsks` overwrites the disk images and `distclean` deletes all
`*.ydsk` files in the source directory. Files you saved on them in CP/M are lost.

There is no `install` target. Run yaze-ag from the source directory.

## Running

Use Windows Terminal, cmd or PowerShell. Building tools are not needed for this.

```bat
cd /d C:\path\to\yaze-ag
.\yaze_bin
```

The Git Bash window (mintty) is not a Windows console, so the keyboard does not
work properly there.

At the start yaze-ag executes the commands in `.yazerc`, which mount the first
drives and boot CP/M 3.1. A CP/M startup script then mounts the other drives and
waits for a key.

| Command in CP/M       | What it does                                     |
|-----------------------|--------------------------------------------------|
| `sys quit`            | leaves the emulator                              |
| `sys`                 | opens the monitor, `go` returns to CP/M          |
| `sys help`            | lists the monitor commands                       |
| `sys mount d somedir` | mounts a Windows directory read-only as drive D: |
| `a:r file.txt`        | copies a file from Windows to CP/M               |
| `a:w file.txt`        | copies a file from CP/M to Windows               |

Names of files and directories must not contain spaces. You can write paths with
`/`, for example `a:r somedir/*.txt`.

## Differences and limits

- Shell commands (`!` in the monitor and in `cdm`) are executed by `cmd.exe`.
- If `HOME` is not set, the user profile directory is used instead.
- Serial ports can be attached by name, for example `attach aux COM3`. This has
  not been tested. Set the line parameters before with the Windows command
  `mode`.

## How the port works

The emulator sources are nearly the same as on Unix. The POSIX functions that
Visual C++ does not have (`termios`, `select`, `mmap`, `dirent`, `glob`, `getopt`
and others) are in `win32/compat.c`. The other headers in `win32` only include
`compat.h`. The Unix makefiles do not use this directory.
