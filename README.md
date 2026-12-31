# outlook

Read the manual:
[tuatara-editor.github.io/tuatara-outlook](https://tuatara-editor.github.io/tuatara-outlook/).

Outlook items (`.msg`), saved mail (`.eml`) and Outlook mailboxes (`.pst`,
`.ost`), read as messages, read only. One of the Tuatara project's packages, not
part of the editor.

It is made for examining mail from evidence. It is no mail client: it signs in
to no account and sends nothing. Nothing in a message is run, an attachment is
opened only when you ask and from a private copy, and the files read are never
changed. A mailbox is read by the package itself, in a sandbox, however large it
is.

Once it is loaded, opening one of these files shows a message, or a list of the
messages of a mailbox, which can be searched, filtered, labelled and copied out.
Labels are kept for you in Tuatara's state directory, by the mailbox's SHA-256
sum; a file of labels copied out and put beside the mailbox
(`archive.pst.labels`) is read, as data, when none are kept, so a case's labels
can travel with its mailbox. Nothing is ever written in a directory set as
evidence (`*evidence-directories*`). The manual says how, with every key,
command and setting.

<picture>
  <source media="(prefers-color-scheme: light)" srcset="media/outlook-light.gif">
  <img alt="A made-up mailbox narrowed to one invoice: the real one from the builder for $1,250.00, a forged one from a look-alike address for $5,950.00 with replies going elsewhere, each PDF opened, and the five messages copied out as saved mail" src="media/outlook.gif">
</picture>

## What it needs

- Tuatara 0.90.74 or later.
- bubblewrap, to read a mailbox. Tuatara needs it for every file from outside.
- WeasyPrint and poppler (its `pdftoppm`), only to see a message as it looks
  (`C-c p`).

| System | Command |
|---|---|
| Fedora | `sudo dnf install bubblewrap weasyprint poppler-utils` |
| openSUSE | `sudo zypper install bubblewrap python3-weasyprint poppler-tools` |
| Ubuntu, Debian | `sudo apt install bubblewrap weasyprint poppler-utils` |
| Arch, Omarchy | `sudo pacman -S bubblewrap python-weasyprint poppler` |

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
   (load-package "outlook" :source "https://github.com/Tuatara-Editor/tuatara-outlook")
   ```

5. **Save** with `C-x C-s`, **quit** with `C-x C-c`, and **start Tuatara
   again**. Answer `y` when it asks whether to load outlook; it asks once.
6. **Check it**: `M-x self-check` says whether WeasyPrint is found; then open
   a `.msg`, `.eml` or `.pst` file.

## One-letter keys

The package binds no key of one character for its own commands, so that its
keys never clash with yours. The lines that bind them are in the manual:
[What outlook is, Keys](https://tuatara-editor.github.io/tuatara-outlook/01-what-outlook-is.html#keys).

## On a machine without internet

Tuatara compiles the package itself, so only fetching it needs the internet.
On a machine with internet:

```sh
git clone https://github.com/Tuatara-Editor/tuatara-outlook
git -C tuatara-outlook verify-commit HEAD
```

The second command checks who signed the last commit. It needs the key from the
installing steps in the keyring of this machine too. Copy `~/yardquit.asc` along
with the directory, to check it on the other machine the same way.

Copy the directory to the other machine, for instance to
`~/tuatara-packages/tuatara-outlook`, install WeasyPrint and poppler there from
the system's own packages, and name the directory in the init file:

```lisp
(load-package "outlook" :source "~/tuatara-packages/tuatara-outlook")
```

Carrying over the compiled files as well, so the other machine skips the
compiling, is in Tuatara's manual, under Packages, "On a machine without
internet".

## Credits

- Microsoft's Open Specifications, MS-CFB and MS-OXMSG: how an Outlook item is
  read and written; MS-PST (revision 11.2): how a mailbox is read and written.
- libpst's `readpst` and libpff's `pffexport`, against which the package's
  reading was checked.
- WeasyPrint: how a message is drawn as it looks.

## Licence

GPL-3.0-or-later; see `LICENSE` at the top of this repository.

## Working on it

```sh
tools/test.sh
```

runs its tests against a Tuatara source tree: `../tuatara` beside this
repository, or `../../tuatara` beside the directory it is in, unless
`TUATARA_SOURCE` names another. How a package is laid out and which of
Tuatara's names it may use are in Tuatara's
[HACKING.org](https://github.com/Tuatara-Editor/tuatara/blob/main/HACKING.org);
bug reports, ideas and how changes are made in
[CONTRIBUTING.md](CONTRIBUTING.md). The manual's source is in `doc/manual/`;
`tools/manual-html.sh` in a Tuatara tree, given this repository's directory,
makes its pages.
