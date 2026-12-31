# palimpsest

Read the manual:
[tuatara-editor.github.io/tuatara-palimpsest](https://tuatara-editor.github.io/tuatara-palimpsest/).

A PDF taken apart into every save it holds, from the original to the latest
edit, and searched for every sign of editing or forgery that examiners of
documents know. A picture (PNG, JPEG or TIFF), as a scanner, a phone or a
picture editor saves one, is examined as one scanned page. One of the Tuatara
project's packages, not part of the editor.

Nothing in the file is run or fetched, and the file is never changed. The
manual says how this is kept, how to read a report, what each check looks for
and what each strength means. `M-x palimpsest` makes a report in the
background.

<picture>
  <source media="(prefers-color-scheme: light)" srcset="media/palimpsest-light.gif">
  <img alt="A made-up brokerage agreement saved twice (the commission changed from 2.5 to 4.0 per cent in a later save, with the original opened as a PDF of its own), then a signed scan whose retyped figure shows as a word with unlike ink framed on the drawn page, and the same checks on a scan saved as a PNG picture." src="media/palimpsest.gif">
</picture>

<picture>
  <source media="(prefers-color-scheme: light)" srcset="media/palimpsest-craft-light.gif">
  <img alt="A contract changed in a PDF editor, levels 1 and 2; the same contract scanned and its pixels edited, level 4; a bank statement whose figures are copies of its own characters, level 3, each copy framed in red" src="media/palimpsest-craft.gif">
</picture>

## What it needs

- Tuatara 0.90.71 or later.
- bubblewrap, for every file: it shuts in the work on each one.
- ImageMagick (or GraphicsMagick) and poppler, to read scanned pages and picture
  files and to draw pages. A PDF without scans is examined without them.

| System | Command |
|---|---|
| Fedora | `sudo dnf install bubblewrap ImageMagick poppler-utils` |
| openSUSE | `sudo zypper install bubblewrap ImageMagick poppler-tools` |
| Ubuntu, Debian | `sudo apt install bubblewrap imagemagick poppler-utils` |
| Arch, Omarchy | `sudo pacman -S bubblewrap imagemagick poppler` |

## Installing it, step by step

1. **Install what it needs**, with the command for your system above.
2. **Trust the key that signs the package.** The package is signed, and Tuatara
   takes it only when the key is in your keyring. This is done once for all
   Tuatara-Editor packages. In a terminal, on the machine or in the container
   where Tuatara runs, fetch the key and look at it:

   ```sh
   curl -fsS https://github.com/YardQuit.gpg -o ~/yardquit.asc
   gpg --show-keys ~/yardquit.asc
   ```

   The fingerprint it shows must be this one, which gpg prints without the
   spaces:

   ```text
   9938 B239 826B 8623 8AF8 FCD8 174D 492D DF3F 6B9D
   ```

   If it is another, stop. If it is this one, import the key:

   ```sh
   gpg --import ~/yardquit.asc
   ```

   If Tuatara has already refused the package for want of the key, run
   `M-x package-update` after the import.
3. **Open your init file**: in Tuatara press `C-x C-f`, type
   `~/.config/tuatara/init.lisp` and press `RET`.
4. **Add this line** to it:

   ```lisp
   (load-package "palimpsest" :source "https://github.com/Tuatara-Editor/tuatara-palimpsest")
   ```

5. **Save** with `C-x C-s`, **quit** with `C-x C-c`, and **start Tuatara
   again**. Answer `y` when it asks whether to load palimpsest; it asks once.
6. **Check it**: open a PDF and run `M-x palimpsest`.

## One-letter keys

The package binds no key of one character. Chapter 2 of the manual gives the
lines that bind them.

## On a machine without internet

Tuatara compiles the package itself, so only fetching it needs the internet.
On a machine with internet:

```sh
git clone https://github.com/Tuatara-Editor/tuatara-palimpsest
git -C tuatara-palimpsest verify-commit HEAD
```

The second command checks who signed the last commit. It needs the key from the
installing steps in the keyring of this machine too. Copy `~/yardquit.asc` along
with the directory, to check it on the other machine the same way.

Copy the directory to the other machine, for instance to
`~/tuatara-packages/tuatara-palimpsest`, install bubblewrap, ImageMagick and
poppler there from the system's own packages, and name the directory in the
init file:

```lisp
(load-package "palimpsest" :source "~/tuatara-packages/tuatara-palimpsest")
```

Carrying over the compiled files as well, so the other machine skips the
compiling, is in Tuatara's manual, under Packages, "On a machine without
internet".

## Credits

- ISO 32000 (the PDF specification): how a PDF is put together and read.
- Saves after a signature: Vladislav Mladenov, Christian Mainka, Karsten
  Meyer zu Selhausen, Martin Grothe and Jörg Schwenk, "1 Trillion Dollar
  Refund: How To Spoof PDF Signatures" (ACM CCS 2019).
- The shadow attacks were described by Christian Mainka, Vladislav Mladenov
  and Simon Rohlmann (Ruhr University Bochum, 2020; NDSS 2021).
- A JPEG's block grid and quantisation tables: Hany Farid, *Photo
  Forensics* (MIT Press, 2016); Eric Kee, Micah K. Johnson and Hany Farid,
  "Digital Image Authentication From JPEG Headers" (IEEE TIFS, 2011).
- Copies the same pixel for pixel: Jessica Fridrich, David Soukal and Jan
  Lukáš, "Detection of Copy-Move Forgery in Digital Images" (DFRWS 2003).

The rules for scanned pages and every threshold were made and measured for
palimpsest; the manual gives each.

## Licence

GPL-3.0-or-later; see `LICENSE` at the top of this repository.

## Working on it

```sh
tools/test.sh
```

runs its tests against a Tuatara source tree: `../tuatara` beside this
repository, or `../../tuatara` beside the directory it is in, unless
`TUATARA_SOURCE` names another. The tests read only PDFs and pictures they
write themselves. How a package is laid out and which of Tuatara's names it
may use are in Tuatara's
[HACKING.org](https://github.com/Tuatara-Editor/tuatara/blob/main/HACKING.org);
bug reports, ideas and how changes are made in
[CONTRIBUTING.md](CONTRIBUTING.md). The manual's source is in `doc/manual/`;
`tools/manual-html.sh` in a Tuatara tree, given this repository's directory,
makes its pages.
