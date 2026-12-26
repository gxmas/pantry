# Change an entry that comes from upstream

A referenced entry installs a component as upstream publishes it. To
change it, store a copy in your catalog, edit the copy, and check it
against upstream from time to time.

The examples use the `unslop` entry of the default catalog, which points
at `pstack/skills/unslop` in cursor/plugins. Run every command in the
folder that holds your `catalog.yaml`, or pass `--dir DIR`.

## Store a copy

1. Copy the entry into the catalog:

   ```sh
   pantry store unslop
   ```

   ```
   stored unslop in components/unslop, from https://github.com/cursor/plugins pstack/skills/unslop at bc697d0
   ```

   Pantry copies the files `pantry install` would take from upstream at
   `source.commit`, with their `LICENSE`, into `components/unslop`. It
   adds one line to the entry in `catalog.yaml`:

   ```yaml
     - name: unslop
       type: skill
       path: components/unslop
   ```

   The rest of `catalog.yaml` stays as it was, comments included.

2. Edit the files in `components/unslop`.
3. Say why the copy differs from upstream in the entry's `source.note`.
4. Run `pantry validate`, then commit the folder and `catalog.yaml`.

If `components/unslop` already exists, `pantry store` stops with
`error: components/unslop already exists` and changes nothing. Move or
delete the folder, then run it again.

If the entry is written on one line, such as `{name: unslop, ...}`,
`pantry store` copies the files but can't add the line. It prints the
line, and you add it to the entry yourself.

## See your changes

Show what your copy changes, compared with upstream at `source.commit`:

```sh
pantry drift unslop
```

```
--- a/SKILL.md (https://github.com/cursor/plugins pstack/skills/unslop at bc697d0)
+++ b/components/unslop/SKILL.md
@@ -1,6 +1,6 @@
 ---
 name: unslop
-description: Cut AI tells from any writing.
+description: Cut AI tells from release notes and docs.
 disable-model-invocation: true
 ---
 
```

Without a name, `pantry drift` lists every stored entry:

```
restate: 1 file changed
unslop: 1 file changed
```

## Find upstream changes

List the entries whose upstream files changed since their
`source.commit`:

```sh
pantry watch
```

```
unslop: 1 new commit changes pstack/skills/unslop (bc697d0 to 2f87c85)
```

Commits that change other parts of cursor/plugins don't count. When
nothing changed, `pantry watch` prints `no upstream changes`.

To take an upstream change into your copy, look at the commits, apply
the change to the files in `components/unslop` by hand, and set
`source.commit` to the new commit. For a referenced entry, setting
`source.commit` is enough.
