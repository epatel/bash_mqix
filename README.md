# MQIX

![MQIX running in cool-retro-term](screenshot.png)

A terminal Qix game written entirely in Bash, faithful to the 1983 VAX original by Rex Croft & Murray Speight (University of Waikato, New Zealand).

Uses authentic VT100 aesthetics: DEC Special Graphics line-drawing characters, ESC #6 double-width lines, and reverse-video filled areas.

## Requirements

- Bash 3.2+
- A terminal that supports VT100/DEC graphics (minimum 40x12)
- Adapts to any terminal size - the playing field scales automatically
- Works great in [cool-retro-term](https://github.com/Swordfish90/cool-retro-term) for the full retro CRT experience

## Running

```bash
bash mqix.sh
```

## Controls

| Key        | Action                                      |
|------------|---------------------------------------------|
| Arrow keys | Move along walls                            |
| Space      | Arm drawing mode                            |
| Arrows     | Draw fence (after arming with space)        |
| q          | Quit                                        |

## Gameplay

You are the player (`*` diamond). Move along the walls of the playing field and claim territory by drawing fences through open space.

1. Press **Space** to arm drawing mode
2. Move off a wall into empty space to start drawing a fence
3. Reach another wall segment to complete the fence
4. Any enclosed area without the Qix inside gets filled and scored

Claim **90%** of the field to advance to the next level. Avoid the bouncing Qix (`*` blinking diamond) - if it touches your trail, you lose a life.

## Note on cool-retro-term

The upstream cool-retro-term has a bug where spaces are not doubled in ESC #6 (DECDWL) double-width mode, causing the playing field to render at half the expected width. A fixed version is available at:

https://github.com/epatel/cool-retro-term/tree/feature/double-width-line-positioning

## Inspiration

Inspired by this video: https://youtu.be/fmu59-R_PK8

## Original Source

The `org_src/` directory contains the original 1983 MQIX source code retrieved from the Wayback Machine:

- `mqix.pas` - Main game logic (Pascal)
- `mqixm.mar` - VAX MACRO assembly (multi-user I/O)
- `mqixh.for` - FORTRAN help screen loader
- `mqixh.scn` - VT100 escape art title screen
- `build.com` - VMS build script

## License

The original MQIX was a university project shared freely on VAX systems. This Bash adaptation is provided for educational and nostalgic purposes.
