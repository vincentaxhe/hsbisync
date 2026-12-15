# hsbisync

A bidirectional file synchronizer between two directories, written in Haskell.
The design was inspired by [Richie765/psync](https://github.com/Richie765/psync);
the [`psync.pl`](psync.pl) in this repository is that project's script (the local
copy has been simplified and lint-fixed, so it is not byte-identical to upstream).

What follows is an English translation of the manual printed by `hsbisync help`
(the tool itself prints it in Chinese).

```text
NAME
     hsbisync - bidirectional file synchronizer between two directories

SYNOPSIS
     hsbisync sync <profile> [--jail <root>]... [--unjail <root>]...
                 [--dryrun]
     hsbisync sync <profile> <root1> <root2> [--jail <root>]...
                 [--unjail <root>]... [--dryrun]
     hsbisync diff <profile>
     hsbisync profile
     hsbisync help
     hsbisync version

DESCRIPTION
     Keeps two directories identical in both directions: local to local, or
     local to a remote host over SSH. The remote side only needs an executable
     hsbisync on its PATH; the local side starts it through ssh and it acts as
     a helper speaking a binary message protocol on stdin/stdout.

SUBCOMMANDS
     help
         Print this manual. Extra arguments are a usage error.

     version
         Print the version (for example: hsbisync 0.5.4). Extra arguments
         are a usage error.

     sync <profile>
         Read the peer address recorded in .bisync/<profile>/repo and sync the
         current directory. Both sync roots must already exist: no directories
         are created and the repo is not rewritten.

     sync <profile> <root1> <root2>
         Sync two roots given explicitly. A missing sync root is created one
         level deep (its parent must already exist); the peer address is
         written to .bisync/<profile>/repo on both ends, so the argument-less
         form can be used afterwards.

         Option --jail <root> (repeatable) only makes sure that end has an
         empty .bisync/link_table.json (nothing happens if it already exists),
         making that end a jail repository. It does not move any links: if that
         end still has real symlinks it refuses and exits (an empty table would
         make them "vanish" in the link phase and propagate a deletion to the
         peer); remove those links by hand first. An end not named by --jail is
         left untouched. The table is repo-wide (not per profile): a repository
         is never half jail, so every profile shares one table. It is a switch,
         so the path stays a positional argument:
             sync p --jail A B
             sync p A --jail B

         Option --unjail <root> (repeatable) only deletes
         .bisync/link_table.json on that end (nothing happens if it is not
         there), turning that end back into an ordinary repository. It only
         removes the file; links are not recreated - whatever sits at those
         paths is synced as ordinary files afterwards. Also a switch, so the
         path stays positional; the same end cannot be named by both --jail and
         --unjail.

         Once an end has settled into one form it should not be flipped back
         and forth: the table --jail creates is empty, so switching back means
         rebuilding the links by hand.

         Option --dryrun: stop right before the confirmation, after printing
         the full action list; nothing is transferred, deleted or recorded.
         The list is printed in one go: no pause between groups.

     diff <profile>
         Read-only preview: changes of the current directory relative to the
         last baseline, with the dimension that changed (size, old and new
         mtime; times shown in the local timezone). No state is written.

     profile
         List the repo of every profile under .bisync/ plus the repo-wide
         ignore rules. Read-only, takes no arguments.

     --helper --passcode=dontrunyourself --root=<path> [--tag=<profile>]
         Internal: the remote half of the process, started locally over ssh.
         --passcode guards against running it by hand.

ROOTS
     Two forms of root address:
         /local/path
         [user@]host:/remote/path
     IPv6 hosts are written in brackets:
         [user@][2001:db8::1]:/remote/path

JAIL REPOSITORIES
     A jail end keeps symlinks only in .bisync/link_table.json and creates none
     on disk; the link target's content is synced as ordinary
     files/directories at the same relative path - which is what a host that
     should just receive config content needs.

     The table is one line of JSON keyed by relative path; empty is {}:
         {"conf":{"target":"/home/a/.config/x","size":19,
                  "mtime":1758300001}}

     size is the link's st_size and mtime the link's own mtime - the link
     phase's comparison key, which a jail end has no lstat to obtain. A
     malformed table is an error, never treated as empty.

     The table is repo-wide, not per profile: an end is either jail or not, so
     every profile shares one table (a profile that syncs later must not see
     link targets as plain directories).

     --jail works on a remote root too: the helper creates the empty table
     there (and refuses if that end still has real links); --unjail works on a
     remote root too (the helper deletes the table).

SYNC PROCEDURE
     A sync runs in 6 steps:

     [1/6] Sync prepare ...
         Roots -> handshake -> repo.
         Roots: in explicit-address mode a missing root is created (one level
         only); in argument-less mode existence is only checked.
         Handshake: ssh over, obtain the absolute path with
         `command -v hsbisync`, then start the helper; the helper reports its
         own executable path and home directory, and every subsequent remote
         call uses that absolute path. The repo is written on both ends only in
         explicit-address mode.

     [2/6] Syncing ignore rules ...
         Unconditionally align .bisync/ignore on both ends: the newer
         side overwrites the older one. This must come first, so that the file
         sets scanned on both ends are comparable. After this step the ignore
         file no longer takes part in file syncing.

     [3/6] Syncing symlinks ...
         Only the link's own lstat is compared (its length is the length of the
         target string, plus the link's own mtime); the link is not followed.
         A jail end has no lstat: the link set and both values come from
         link_table.json. If the link structures on the two ends do not agree
         (unresolved conflicts, actions that did not land, or a refusal at the
         confirmation prompt), steps 4 to 6 are skipped entirely. The reason:
         the file phase compares by relative path + (size, mtime), which assumes
         that the same path refers to the same object on both ends; when links
         are not aligned that assumption fails.

         A deletion is carried one step further: a link dropped from the
         baseline this run (link_deleted) is also deleted on the peer when the
         peer still holds the same link (same length and mtime) - otherwise the
         relay would see it as "new" on the next run and pull it back. Once the
         peer drops the link, the real files it pointed to are out of scope, so
         they are not deleted.

         When there is work the actions are listed group by group, exactly as in
         step 6: each group is followed by its own count, the middle groups wait
         on the same line for one key while the last group does not (it goes
         straight to Total); Total comes last, y executes, any other key aborts.
         Nothing is printed when the link structures already agree.

     [4/6] Reading states ...
         Both ends are scanned in parallel (each filtered by the now-identical
         ignore rules) and compared with their own baseline. The scan is
         depth-first over real directories. A symlink is followed at most once:

           * a link on a normal path is resolved once: a link to a directory is
             walked as a directory, a link to a file is recorded as an ordinary
             file (size/mtime taken from the target);

           * after that one hop, a further link is not entered, but the link
             itself is recorded as an entry (size/mtime from lstat) and is
             copied, updated or deleted as a link;

           * a link pointing to another link, or a dangling link, is not
             followed either.

         This keeps the scan from expanding arbitrarily deep structures and
         from looping on links that point at each other.

         Empty directories are removed along the way with rmdir (never a
         recursive delete), each end cleaning up its own.

     [5/6] Computing sync actions ...
         Comparison key = relative path + size + integer-second mtime; the mode
         does not take part.
         Pseudo-conflicts that resolve automatically:
             both sides new or updated, with the same size and integer-second
             mtime
                 -> considered already in sync, nothing is transferred
             both sides deleted -> only recorded, no files touched
         A deletion propagates only when the other side has not changed; if it
         has changed, that is a conflict. Real conflicts are marked unresolvable
         and left to the user. If there is nothing to do, step 6 is not entered.

         When there is work, files that are about to be transferred or are in
         conflict, and whose size matches on both ends, get an extra content
         check: the BLAKE3 of each pair is compared. Equal ones are downgraded
         to record-only, with the older end's mtime aligned to the newer one;
         different ones keep their original verdict.
         After the content and rename checks the counts are printed together
         with the final action totals (MV included, zeros shown), then the run
         pauses for any key before entering [6/6] (not with --dryrun). The
         rename check always reports too: "MV: not needed" when there are no
         candidates, otherwise "MV: 0" or the number matched.

     [6/6] Sync and record files ...
         Entered only when there is work. The final actions are listed group by
         group in execution order (del / add / MV / DEL / ADD / conflicts),
         skipping empty groups; each group is followed by its own count. After
         the middle groups the run waits on the same line for one key press (no
         Enter, not echoed); the last group does not pause and Total follows
         directly. The pause only happens when the local stdin is a terminal;
         pipes and redirections (including --dryrun) run straight through.
         Ctrl-C aborts the whole sync at any point. After the last group Total
         is printed (non-zero items only), "Proceed? [y/N]" is asked once: y
         executes immediately, any other key (Enter included) aborts.
         Execution follows the same order as display: del record, add record,
         MV rename, DEL delete, ADD transfer. Deletions come before transfers
         because the shape of a path may have changed (a file on one end, a
         directory of the same name on the other): until the old placeholder is
         removed, a transfer would have to create that same-named directory and
         hit EEXIST.
         If a local file that is about to be deleted and a file that is about
         to be received have the same size and the BLAKE3 check above says
         their contents match, the local file is simply renamed to the new
         name; no content is transferred. On a remote end the same happens
         through the helper's move command. Pairing only happens within the
         same link context: a file under a traversed symlink is never paired
         with one outside it, and vice versa.
         Writes to disk are atomic: a .hsbisync-tmp<pid>-<seq>.tmp file is
         created in the target's directory, given the right mode and mtime, and
         renamed onto the target name only after the hash check passes.
         Verification happens before the rename; on failure the temporary file
         is discarded and the original file is untouched. An interrupted
         transfer (Ctrl-C, SIGTERM, ssh disconnect) removes its incomplete
         temporary files; only kill -9 or power loss leaves them behind.

FILES
     .bisync/<profile>/repo
         Address history of the peer, one per line. Appended on both ends by
         sync <profile> <root1> <root2> (no dedup). The argument-less form
         tries lines from the last one backwards; it exits if the two ends
         have different line counts.

     .bisync/ignore
         The ignore rules, gitignore syntax. Repo-wide (every profile shares
         it); aligned on both ends by step 2.

     .bisync/link_table.json
         The link table of a jail repository; never synced. Its presence makes
         the end jail; the --jail / --unjail switches move between forms. It is
         repo-wide: every profile shares it.

     The three baseline files (one set for the file tree and one for the
     symlink tree, with the same shape):

     .bisync/<profile>/state          snapshot taken at the last sync
     .bisync/<profile>/added          entries added since the last sync (log)
     .bisync/<profile>/deleted        names deleted since the last sync (log)
     .bisync/<profile>/link_state     the same, for the symlink tree
     .bisync/<profile>/link_added
     .bisync/<profile>/link_deleted

     state is the snapshot from the last sync, added / deleted are the deltas
     since then. A snapshot alone cannot tell the direction of a change: a file
     present on one end but absent from the other - was it added or deleted?
     Only a baseline gives a reference, and only then do changes have a
     direction.

     Each profile describes one sync relationship (one peer plus one set of
     baselines), and each end keeps its own copy. The .bisync directory itself
     never takes part in syncing; the ignore file is aligned by step 2.

IGNORE RULES
     .bisync/ignore filters the file tree at scan time using gitignore syntax
     (implemented by gitignore-ospath): ignored entries are
     invisible to sync - not deleted, not transferred. The ignore file itself is
     aligned on both ends by step 2. It is repo-wide, not per profile.

     Hidden files get no special treatment; .git/ and friends are synced as
     well. The .bisync directory itself is always skipped. The tool's temporary
     files (.hsbisync-tmp*) take part in sync like any other file.

EXIT STATUS
     0    Finished normally. Includes Nothing to do., Aborted. printed when the
          user declines at the confirmation, and the case where the symlink
          phase stops with a single line of explanation.
     1    Bad arguments, or a pre-flight check failed.
     Diagnostics go to standard output in the form Error: <message>.

ENVIRONMENT
     The process is pinned to UTF-8 (file names, arguments, contents, handles),
     independent of LANG and LC_ALL, so the local side and the remote helper
     behave identically.

LIMITATIONS
     Remote requirements: passwordless ssh, and a same-version hsbisync on the
     login shell's PATH.

     Conflicts: if both sides changed the same file it is a conflict - no
     automatic merge, only a list for a human to handle. No history is kept, so
     there is no rollback.

     File transfer: payloads are streamed in 64 KiB chunks - read while
     sending, written while receiving - so peak memory depends on the chunk
     size, not on the file size. No delta transfer, and no resumable transfer
     either (a rerun after an interruption starts over from the beginning).
     Temporary files left by an interruption are not cleaned up automatically
     and may be synced as ordinary files. No fsync.

EXAMPLES
     First sync:
         hsbisync sync local xx-cli user@host:project/xx-cli

     Afterwards:
         hsbisync sync local

     Inspect changes:
         hsbisync diff local

     List all profiles:
         hsbisync profile
```
