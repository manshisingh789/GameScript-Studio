# LumenScript Studio Engine API

This document describes the host API available to LumenScript programs. It is
an embedded scripting API, not a network or HTTP API. The exported names are
declared in [`HostBindings.hs`](../lumenscript-studio/src/HostBindings.hs);
descriptions, signatures, search, and editor completions are surfaced through
[`ApiCatalog.hs`](../lumenscript-studio/src/ApiCatalog.hs).

## Types and calling conventions

| Type | Meaning |
| --- | --- |
| `int` | Integer value |
| `string` | Text value |
| `bool` | Boolean value |
| `void` | No returned value |

Object members use `object.member(...)`; global functions are called by name.
Methods and functions return `void` in the current API. The API catalog can be
searched case-insensitively and provides prefix completions for object names,
global functions, and members after a dot.

## Objects

### `player`

The controllable character. It starts in the middle of the simulation grid.

| Member | Signature | Description |
| --- | --- | --- |
| `distance` | `player.distance: int` | Cumulative progress. Starts at `0`; increases by `1` for each `player.jump()` and by `2` for each global `dash()`. |
| `level` | `player.level: int` | Starts at `1`; increases by `1` on every third `player.jump()`. |
| `jump` | `player.jump() -> void` | Records a jump and increases distance by `1`. Every third jump raises the level. It does not move the player on the grid. |

### `enemy`

A single patrolling enemy that starts in the top-left corner and moves right.

| Member | Signature | Description |
| --- | --- | --- |
| `attack` | `enemy.attack() -> void` | Records an attack in the simulation event log; it does not otherwise change the world. |
| `patrol` | `enemy.patrol() -> void` | Moves the enemy one cell along the top row and turns around at either grid edge. |

### `npc`

A single non-player character that starts in the bottom-right corner.

| Member | Signature | Description |
| --- | --- | --- |
| `say` | `npc.say(text: string) -> void` | Sets the NPC's last dialogue line to `text`. |

## Global functions

| Function | Signature | Description |
| --- | --- | --- |
| `print` | `print(text: string) -> void` | Adds a print entry to the simulation log. It does not change the world state. |
| `jump` | `jump() -> void` | Same effect as `player.jump()`. |
| `dash` | `dash() -> void` | Adds `2` to the player's distance; it does not change jumps or level. |

## Example

The following example is also available as
[`demos/api_integration.lum`](../lumenscript-studio/demos/api_integration.lum):

```lumenscript
let progress = player.distance
let level = player.level

on key_press j: {
    player.jump()
    print("Player jumped!")
    progress = player.distance
    level = player.level
}

on key_press d: {
    dash()
    print(player.distance)
}

on key_press e: {
    enemy.patrol()
}

on key_press a: {
    enemy.attack()
}

on key_press n: {
    npc.say("Hello, traveler!")
}

on key_press g: {
    jump()
}
```

## Runtime and implementation notes

- Property reads return the current values from the simulation world when
  exposed by the active host environment.
- The current bytecode generator does not generate code for assignments to
  object members. Read `player.distance` and `player.level`; do not rely on
  scripts assigning to them.
- `enemy.attack()` and `print(...)` are observable in the simulation log.
  `enemy.patrol()`, `npc.say(...)`, `player.jump()`, `jump()`, and `dash()`
  update the simulation state as described above.
- The editor's API explorer derives its member list from `HostBindings`.
  Adding a host binding makes it part of the catalog; add a corresponding
  description in `ApiCatalog.hs` as well.

## Related documentation

- [User manual](user_manual.md)
- [Test cases and test reports](test_cases_and_test_reports.md)