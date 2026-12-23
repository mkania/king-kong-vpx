# King Kong MOTI Premium

A Visual Pinball X table for King Kong: Myth of Terror Island (Premium), with train, kick target and decal fixes.

Based on "Kong Island Free" (Premium P2 Free - CinemaGI + VLM backpanel) by **TheSupremacyCabinet**. Decal artwork is Stern's, from King Kong: Myth of Terror Island.

This repo holds the table unpacked into separate files, so changes can be tracked. See [Building the table](#building-the-table) to turn it into a playable `.vpx`.

## Requirements

- Visual Pinball X 10.9
- The VPMU plugin (VPMUnleashed), 1.2.16 or newer recommended
- The `kkong_103h` ROM set (code 1.03, needs VPMU 1.4.0 or newer) or `kkong_101h` (code 1.01); not included

## What's in this repo

| Path | What it is |
|---|---|
| `table/` | The unpacked table: script, parts, images, meshes and sounds |
| `table/script.vbs` | The table script |
| `King Kong MOTI Premium.nix` | Score view layout. It puts VPMU's SPIKE 2 LCD on the VPX 10.9 score view (DMD) window. |
| `King Kong MOTI Premium.directb2s` | Backglass |

Keep the `.nix` and `.directb2s` files next to the built `.vpx`, with the same name as the table.

## Building the table

VPX converts between the `table` folder and a `.vpx` from the command line. Run these in PowerShell from the repo folder, and change the path to VPX to match your install.

Build the `.vpx`:

```powershell
$vpx = "C:\vPinball\vpx10.9\VPinballX_BGFX64.exe"
Start-Process -Wait $vpx -ArgumentList "-Convert `"$PWD\table`" `"$PWD\King Kong MOTI Premium.vpx`""
```

After editing the table in VPX, unpack it again to see your changes in Git. The output folder must already exist:

```powershell
Start-Process -Wait $vpx -ArgumentList "-Convert `"$PWD\King Kong MOTI Premium.vpx`" `"$PWD\table`""
```

The built `.vpx` is over GitHub's 100 MB file limit, so don't commit it.

## What changed from the original

These parts of the table were changed. Every other part, image, sound and mesh is the same as the original.

- The table script
- The center ramp's texture and its three lock lights
- The biplane ramp's texture, mesh UVs, material and depth setting
- The textures of the two spinners, the four KONG drop targets and eight standup targets
- The train guide wires' mesh and guide wall
- The playfield image (sharpened)
- The left ramp bend's wall height, plus a new invisible cover over it
- The back panel's image and its four light layers
- The ISLAND JACKPOT sign's image, mesh and arrow light
- New parts: the biplane sign and the skull plastic, plus the lit overlays for the two signs
- Three playfield lights (lamps 136, 138 and 139) are hidden, because the signs show those lamps now

### Train dump

- The train car now lifts on its right-end hinge (left end up) when it dumps the multiball balls. It used to roll toward the player on its long axis.
- The balls in the car rise with it, slide down the lifted car to its open right end and drop out, instead of falling straight through the floor. They land beside the car and come down the right side.

Settings, near the train code in the script:

| Setting | Default | What it does |
|---|---|---|
| `PMTipDeg` | `60` | How far the car lifts, in degrees |
| `PMSlideG` | `.011` | How fast the balls slide out (lower = they ride higher before falling) |

### Left ramp U-turn bend

- Hard shots up the left ramp used to jump over the walls of the clear bend at the top, or hit the biplane ramp crossing above it and roll back. The bend's invisible walls are taller (62 to 78, the most that fits under the biplane ramp), and an invisible cover (CliffBendCover) keeps the ball in. Hard shots now go round the bend and down the wire ramp.
- Suggested by the Discord community.

### Kong's arm

With VPMU 1.4.0 the game moves Kong itself, on both ROM sets, and the table follows it. Older VPMU (tested on 1.2.17 and 1.3.0) passes Kong's motors only their rest position at start-up, so there two of his moves are scripted, timed from a video of the real machine:

- **Train punch:** when the train dumps two or more balls (multiball start), Kong winds up and swings his left arm across the car, and the car tips as the arm lands, 0.6 seconds after the game's signal. Dumps with one ball or none tip at once, as before.
- **Mode select shake:** while the "select island scene" screen is up, Kong turns and shakes his left arm in bursts. The script recognises the screen by a ball held in the gong VUK while the inserts pulse together.

If the game ever sends real motor levels, the scripted moves switch off. Settings, near `Sub PMServo` in the script:

| Setting | Default | What it does |
|---|---|---|
| `KongMoves` | `True` | `False` turns both moves off, and the train always tips at once |
| `KATipDelay` | `600` | Milliseconds from the dump signal to the car starting to lift |
### Right orbit kick target

- When the game fires the kick target (coil 19), the ball is now sent back the way it came: around the loop and out the right orbit. Before, it was pushed down off the target into the gong VUK, which sent it up the ramp.
- When the game does not fire the kick target, the ball still drops into the gong VUK as before.
- The kick strength (60) is set in `Sub PadKickTarget`. It was raised from 40 on a suggestion from the Discord community, to feel closer to the real machine.

### Center ramp art

- The center train ramp had a tiny metal texture stretched across the whole table, so it looked smeared. It now has its own texture built from the real ramp decal (sheet part -80: the train car with MULTIBALL, LOCK 2 and LOCK 1 plaques), taken from a photo of the decal sheet and straightened to fit the ramp.
- The plaques sit on the table's lock lights, and the three lock lights are reshaped to match them.
- A steel kick plate at the bottom and drawn track at the top fill the ramp past the ends of the decal.

### Biplane ramp decal

- The clear biplane ramp now has its floor decal: the pink, magenta and violet sky, unrolled from a top-down photo of the real ramp along the climb and the hook. The photo shows the decal through the plastic, so the art is soft; gaps hidden by glare or the BIPLANE sign are filled from the surrounding colors. The entrance stays clear plastic over the metal flap.
- Two cream biplanes with smoke trails, redrawn in the decal's style, sit on the climb and in the drop section after the hook.
- The decal floor is opaque, and the ramp now writes depth so the clear rims and the lower U-turn underneath no longer draw over it. The walls stay clear.

### Spinners

Both spinners carry the Kong face decals from the sheet:

| Spinner | Front | Back |
|---|---|---|
| Left orbit | -40 | -41 |
| Center | -50 | -51 |

### KONG drop targets

The left 4-bank drop targets are black plastic with the K-O-N-G letter decals (sheet parts -10 to -13), K at the upper left through G nearest the flipper.

### Standup targets

Eight standup targets carry their sheet decals instead of the generic bullseye:

- Lower-left 3-bank: -20, -21 and -22
- Tikis: -31 and -33
- Gold idols: -34 and -35
- One more: -32

Which decal sits on which target was matched by shape and color from a playfield photo, so a few may be swapped compared to the real machine.

### Train guide wires

The two straight wires in front of the train ran on toward the center spinner and ended in mid air. They guarded the old dump, when the car tipped toward the player. They are trimmed back to the short hook at the car's right end, where the balls now come out, along with the invisible guide wall behind them. A scripted three-ball dump runs the same as before.

### Playfield art

- The whole playfield image is sharpened with Real-ESRGAN (the anime/cartoon model): the original image was shrunk to a quarter and enlarged 4x again, to 3608x8192. Outlines, lettering and colors are much cleaner. The art itself is the table's own; no other images were added.
- Text that was already unreadable in the original (for example "800ft" and the small print under ISLAND JACKPOT) stays garbled, and a few small drawings look slightly restyled.

### Back panel

- The back panel art is sharpened with Real-ESRGAN, and its cutouts and bolt holes are filled in. The filled areas (lower volcano, sky, jungle, waterfall and a few buildings) are painted to match the art around them; they are not Stern's original artwork.
- The four light layers over the panel are remade to match the new art.
- The skull plastic (part -92) now stands in front of the left side, cut from a photo of the real machine.

### Biplane sign

- The BIPLANE / SUPER JACKPOT sign (part -84) now stands behind the top of the biplane ramp. Its art is straightened from a photo of the real machine.
- The BIPLANE star is lamp 139 and the red SUPER JACKPOT light is lamp 138. Before, these two lamps lit the playfield under the ramp.

### ISLAND JACKPOT sign

- The LIGHT ISLAND JACKPOT sign (part -81) has cleaner art from the same photo as the skull. It is slightly larger and sits higher, so it no longer cuts through the metal guide, the bracket and the left ramp.
- Its arrow is lamp 136. Before, the arrow was painted permanently lit and the lamp lit the playfield beside the sign.

The sign lamps are handled in `Sub BSInput` and `Sub BSDraw` in the script. They were matched by the table's own lamp names.
### ROM version

- The table picks the game code itself when it starts: 1.03 (`kkong_103h`) if VPMU knows it and its zip is there, otherwise 1.01 (`kkong_101h`). Each keeps its own scores and settings.
- To always use one version, set `KongRom` near the top of the script, e.g. `Const KongRom = "kkong_101h"`.
- The first start of a new version can open Stern's Guided Setup menu: use the service keys (7 back, 8 minus, 9 plus, 0 select), then Save & Exit.

### VPMU start

- The table uses VPMU 1.2.16's start: it makes VPMU's controller and names the game, and the plugin adds `spike2.vbs` itself. VPMU's "this table's script is out of date" notice no longer shows.
- With VPMU older than 1.2.16 (which adds nothing), the table loads `spike2.vbs` itself as before and keeps VPMU as the controller, so it also runs with a stock `spike2.vbs`.
