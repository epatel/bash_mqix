#!/usr/bin/env bash
#
# MQIX - Terminal Qix in pure Bash
#
# Faithful to the 1983 VAX original by Rex Croft & Murray Speight
# University of Waikato, New Zealand
#
# Uses DEC Special Graphics line-drawing characters for authentic VT look
# Single-player adaptation with a bouncing Qix entity
#

# ── Configuration ───────────────────────────────────────────
GRID_W=40
GRID_H=22
TERM_COLS=80
TERM_ROWS=24
TARGET_PCT=90
QIX_INTERVAL=3
MIN_W=20
MIN_H=10

# ── Line-drawing lookup ────────────────────────────────────
# Connectivity bits: UP=1 LEFT=2 RIGHT=4 DOWN=8
# Index=bitmask → DEC graphics char
BCHAR=(' ' 'x' 'q' 'j' 'q' 'm' 'q' 'v' 'x' 'x' 'k' 'u' 'l' 't' 'w' 'n')

# ── Game state ──────────────────────────────────────────────
declare -a grid
declare -a is_trail
px=0; py=0; pdx=0; pdy=0
creating=0; can_create=0
entry_dx=0; entry_dy=0
ch_on=' '
start_wx=-1; start_wy=-1; start_wch=' '
qx=0; qy=0; qdx=1; qdy=1
lives=3; score=0; level=1
area_filled=0
game_over=0; won=0; frame=0
need_full=1; need_status=1
opx=0; opy=0; oqx=0; oqy=0
trail_x=-1; trail_y=-1; trail_ch=' '

# ── Terminal ────────────────────────────────────────────────
setup_term() {
    local size
    size=$(stty size 2>/dev/null) || size="24 80"
    TERM_ROWS=${size% *}; TERM_COLS=${size#* }
    # Grid width = half terminal cols (ESC #6 doubles each char)
    # Grid height = terminal rows minus 2 status lines
    GRID_W=$((TERM_COLS / 2))
    GRID_H=$((TERM_ROWS - 2))
    if ((GRID_W < MIN_W || GRID_H < MIN_H)); then
        printf 'Terminal too small (%dx%d). Need at least %dx%d.\n' \
            "$TERM_COLS" "$TERM_ROWS" "$((MIN_W*2))" "$((MIN_H+2))"
        exit 1
    fi
    tput smcup 2>/dev/null || true
    printf '\033[?25l'
    stty -echo -icanon min 0 time 1 2>/dev/null
    clear
}

cleanup_term() {
    printf '\033(B\033[0m\033[?25h'
    tput rmcup 2>/dev/null || true
    stty sane 2>/dev/null || true
}
trap cleanup_term EXIT INT TERM

# ── Helpers ─────────────────────────────────────────────────
# Get connectivity bits for a char → sets _b
get_bits() {
    case "$1" in
        x) _b=9;; q) _b=6;; l) _b=12;; k) _b=10;; m) _b=5;; j) _b=3;;
        t) _b=13;; u) _b=11;; w) _b=14;; v) _b=7;; n) _b=15;; *) _b=0;;
    esac
}

is_wall() {
    case "$1" in q|x|l|k|m|j|t|u|w|v|n) return 0;; *) return 1;; esac
}

# Direction (dx,dy) → bit
dir_bit() {
    if (($2<0)); then _db=1; elif (($2>0)); then _db=8
    elif (($1<0)); then _db=2; elif (($1>0)); then _db=4; else _db=0; fi
}

# Opposite direction bit
opp_bit() {
    if (($2<0)); then _db=8; elif (($2>0)); then _db=1
    elif (($1<0)); then _db=4; elif (($1>0)); then _db=2; else _db=0; fi
}

# ── Grid init ───────────────────────────────────────────────
init_grid() {
    grid=(); is_trail=()
    local x y
    for ((y=0; y<GRID_H; y++)); do
        for ((x=0; x<GRID_W; x++)); do
            is_trail+=(0)
            if   ((y==0 && x==0)); then grid+=('l')
            elif ((y==0 && x==GRID_W-1)); then grid+=('k')
            elif ((y==GRID_H-1 && x==0)); then grid+=('m')
            elif ((y==GRID_H-1 && x==GRID_W-1)); then grid+=('j')
            elif ((y==0 || y==GRID_H-1)); then grid+=('q')
            elif ((x==0 || x==GRID_W-1)); then grid+=('x')
            else grid+=(' ')
            fi
        done
    done
    area_filled=$((GRID_W*2 + (GRID_H-2)*2))
    px=$((GRID_W/2)); py=0
    ch_on="${grid[$((py*GRID_W+px))]}"
    pdx=0; pdy=0; creating=0; can_create=0
    qx=$((GRID_W/2)); qy=$((GRID_H/2))
    qdx=1; qdy=1
    need_full=1; need_status=1
}

# ── Rendering ───────────────────────────────────────────────
render_full() {
    local buf="\033[H"
    local idx=0 x y ch
    for ((y=0; y<GRID_H; y++)); do
        buf+="\033#6\033(0"
        for ((x=0; x<GRID_W; x++)); do
            ch="${grid[$idx]}"
            if ((x==px && y==py)); then
                buf+="\033[1m\`\033[0m\033(0"
            elif ((x==qx && y==qy)); then
                buf+="\033[1;5m\`\033[0m\033(0"
            elif [[ "$ch" == "a" ]]; then
                buf+="\033[7ma\033[0m\033(0"
            else
                buf+="$ch"
            fi
            ((idx++))
        done
        buf+=$'\r\n'
    done
    buf+="\033(B"
    printf '%b' "$buf"
    need_full=0
}

render_delta() {
    local buf=""
    # Restore old player cell
    if ((opx!=px || opy!=py)); then
        local oi=$((opy*GRID_W+opx))
        local och="${grid[$oi]}"
        buf+="\033[$((opy+1));$((opx+1))H\033(0"
        if [[ "$och" == "a" ]]; then
            buf+="\033[7ma\033[0m"
        else
            buf+="$och"
        fi
    fi
    # Restore old Qix cell
    if ((oqx!=qx || oqy!=qy)); then
        local qi=$((oqy*GRID_W+oqx))
        local qch="${grid[$qi]}"
        buf+="\033[$((oqy+1));$((oqx+1))H\033(0"
        if [[ "$qch" == "a" ]]; then
            buf+="\033[7ma\033[0m"
        else
            buf+="$qch"
        fi
    fi
    # Draw trail cell
    if ((trail_x>=0)); then
        buf+="\033[$((trail_y+1));$((trail_x+1))H\033(0${trail_ch}"
    fi
    # Draw player (bold diamond)
    buf+="\033[$((py+1));$((px+1))H\033(0\033[1m\`\033[0m"
    # Draw Qix (blinking diamond)
    buf+="\033[$((qy+1));$((qx+1))H\033(0\033[1;5m\`\033[0m"
    printf '%b' "$buf"
}

render_status() {
    local pct=$((area_filled * 100 / (GRID_W * GRID_H)))
    printf '\033(B'
    printf '\033[%d;1H\033#5\033[K' $((GRID_H+1))
    printf ' Score: \033[1m%d\033[0m  Lives: ' "$score"
    local i; for ((i=0; i<lives; i++)); do printf '\033[1m*\033[0m '; done
    printf ' Claimed: %d%%/%d%%  Level: %d' "$pct" "$TARGET_PCT" "$level"
    printf '\033[%d;1H\033#5\033[K' $((GRID_H+2))
    if ((can_create)); then
        printf ' \033[2mArrows = move  SPACE = draw armed  q = quit\033[0m'
    else
        printf ' \033[2mArrows = move  SPACE = arm draw    q = quit\033[0m'
    fi
    need_status=0
}

# ── Input ───────────────────────────────────────────────────
# read WITHOUT -n so bash does NOT override our stty min/time settings.
# With stty min 0 time 1, read() returns after ~100ms if no data,
# giving us non-blocking input AND frame pacing (~10fps).
# Full escape sequences (e.g. ESC[A) arrive in one read.
read_key() {
    local key=""
    IFS= read -rs key 2>/dev/null || true
    [[ -z "$key" ]] && return
    # Only quit on bare q/Q, not inside escape sequences
    if [[ "$key" != *$'\x1b'* ]] && [[ "$key" == *[qQ]* ]]; then
        game_over=1; return
    fi
    # Space bar arms drawing (like original MQIX)
    if [[ "$key" == *" "* ]]; then
        can_create=1
        need_status=1
    fi
    if   [[ "$key" == *$'\x1b[A'* ]]; then pdy=-1; pdx=0
    elif [[ "$key" == *$'\x1b[B'* ]]; then pdy=1;  pdx=0
    elif [[ "$key" == *$'\x1b[C'* ]]; then pdx=1;  pdy=0
    elif [[ "$key" == *$'\x1b[D'* ]]; then pdx=-1; pdy=0
    fi
}

# ── Trail character helpers ─────────────────────────────────
# Set trail char based on entry/exit directions
set_trail() {
    local x=$1 y=$2 edx=$3 edy=$4 xdx=$5 xdy=$6
    local bits=0
    opp_bit $edx $edy; ((bits|=_db))
    dir_bit $xdx $xdy; ((bits|=_db))
    local ch="${BCHAR[$bits]}"
    local idx=$((y*GRID_W+x))
    grid[$idx]="$ch"
    is_trail[$idx]=1
    trail_x=$x; trail_y=$y; trail_ch="$ch"
}

# Update wall cell to add a connection
update_wall() {
    local x=$1 y=$2 dx=$3 dy=$4 leaving=$5
    local idx=$((y*GRID_W+x))
    local ch="${grid[$idx]}"
    get_bits "$ch"; local bits=$_b
    if ((leaving)); then
        dir_bit $dx $dy; ((bits|=_db))
    else
        opp_bit $dx $dy; ((bits|=_db))
    fi
    grid[$idx]="${BCHAR[$bits]}"
    trail_x=$x; trail_y=$y; trail_ch="${BCHAR[$bits]}"
}

# ── Player movement ─────────────────────────────────────────
# Follows original MQIX Add_head logic:
# - Direction persists between frames (auto wall-following)
# - Space bar arms drawing; only then can you leave a wall
# - Trail only completes onto walls, not filled areas
# - Can't walk onto filled areas
move_player() {
    trail_x=-1; trail_y=-1
    if ((pdx==0 && pdy==0)); then return; fi

    local nx=$((px+pdx)) ny=$((py+pdy))
    if ((nx<0 || nx>=GRID_W || ny<0 || ny>=GRID_H)); then
        if ((!creating)); then pdx=0; pdy=0; fi
        return
    fi

    local ni=$((ny*GRID_W+nx))
    local target="${grid[$ni]}"

    if ((creating)); then
        # Prevent reversal
        if ((pdx==-entry_dx && pdy==-entry_dy)); then
            pdx=$entry_dx; pdy=$entry_dy; return
        fi
        if [[ "$target" == " " ]]; then
            # Continue trail
            set_trail $px $py $entry_dx $entry_dy $pdx $pdy
            entry_dx=$pdx; entry_dy=$pdy
            area_filled=$((area_filled+1))
            px=$nx; py=$ny
        elif ((is_trail[$ni])); then
            # Hit own trail — lose life
            lose_life
        elif is_wall "$target"; then
            # Complete trail (only onto walls, not filled areas)
            set_trail $px $py $entry_dx $entry_dy $pdx $pdy
            update_wall $nx $ny $pdx $pdy 0
            ch_on="${grid[$ni]}"
            px=$nx; py=$ny
            creating=0; can_create=0; pdx=0; pdy=0
            printf '\a'  # Bell on completion (like original)
            complete_trail
            need_status=1
        fi
        # If target is filled ('a'), do nothing — can't complete there
    else
        # On wall — check if direction follows wall connectivity
        local can_follow=0
        if is_wall "$ch_on"; then
            get_bits "$ch_on"; dir_bit $pdx $pdy
            if ((_b & _db)); then can_follow=1; fi
        fi

        if ((can_follow)); then
            # Follow along wall (only walls, not filled areas)
            if is_wall "$target"; then
                ch_on="$target"; px=$nx; py=$ny
                # Direction persists — don't clear pdx/pdy
            else
                pdx=0; pdy=0
            fi
        else
            # Direction doesn't follow wall — try to start drawing
            if [[ "$target" == " " ]] && ((can_create)); then
                creating=1; entry_dx=$pdx; entry_dy=$pdy
                start_wx=$px; start_wy=$py; start_wch="$ch_on"
                if is_wall "$ch_on"; then
                    update_wall $px $py $pdx $pdy 1
                fi
                area_filled=$((area_filled+1))
                is_trail[$((py*GRID_W+px))]=0
                px=$nx; py=$ny
            else
                # Can't create or target not empty — stop
                pdx=0; pdy=0
            fi
        fi
    fi
}

# ── Fill ────────────────────────────────────────────────────
complete_trail() {
    local i
    # Clear trail flags
    for ((i=0; i<GRID_W*GRID_H; i++)); do is_trail[$i]=0; done

    # BFS from Qix (8-connected) marking reachable empty cells
    local qi=$((qy*GRID_W+qx))
    if [[ "${grid[$qi]}" == " " ]]; then
        grid[$qi]='~'
        local -a bx by
        local front=0 back=0
        bx[$back]=$qx; by[$back]=$qy; ((back++)) || true
        local cx cy nx ny ni dx dy
        while ((front<back)); do
            cx=${bx[$front]}; cy=${by[$front]}; ((front++)) || true
            for dy in -1 0 1; do
                for dx in -1 0 1; do
                    ((dx==0 && dy==0)) && continue
                    nx=$((cx+dx)); ny=$((cy+dy))
                    if ((nx>=0 && nx<GRID_W && ny>=0 && ny<GRID_H)); then
                        ni=$((ny*GRID_W+nx))
                        if [[ "${grid[$ni]}" == " " ]]; then
                            grid[$ni]='~'
                            bx[$back]=$nx; by[$back]=$ny; ((back++)) || true
                        fi
                    fi
                done
            done
        done
    fi

    # Fill unreachable, restore reachable
    local filled=0
    for ((i=0; i<GRID_W*GRID_H; i++)); do
        if [[ "${grid[$i]}" == "~" ]]; then
            grid[$i]=' '
        elif [[ "${grid[$i]}" == " " ]]; then
            grid[$i]='a'
            ((filled++)) || true
        fi
    done

    score=$((score + filled))
    area_filled=$((area_filled + filled))
    need_full=1; need_status=1

    local pct=$((area_filled * 100 / (GRID_W * GRID_H)))
    if ((pct >= TARGET_PCT)); then won=1; game_over=1; fi
}

# ── Qix ────────────────────────────────────────────────────
move_qix() {
    if ((RANDOM % 10 == 0)); then
        qdx=$(( (RANDOM % 3) - 1 ))
        qdy=$(( (RANDOM % 3) - 1 ))
        if ((qdx==0 && qdy==0)); then qdx=1; fi
    fi

    local nx ny ni
    # Try current direction
    nx=$((qx+qdx)); ny=$((qy+qdy)); ni=$((ny*GRID_W+nx))
    if ((nx>0 && nx<GRID_W-1 && ny>0 && ny<GRID_H-1)); then
        if [[ "${grid[$ni]}" == " " ]]; then
            qx=$nx; qy=$ny
            # Check collision with player while creating
            if ((creating && qx==px && qy==py)); then lose_life; fi
            return
        fi
        if ((is_trail[$ni])); then lose_life; return; fi
    fi
    # Bounce X
    nx=$((qx-qdx)); ny=$((qy+qdy)); ni=$((ny*GRID_W+nx))
    if ((nx>0 && nx<GRID_W-1 && ny>0 && ny<GRID_H-1)); then
        if [[ "${grid[$ni]}" == " " ]]; then
            qdx=$((-qdx)); qx=$nx; qy=$ny
            if ((creating && qx==px && qy==py)); then lose_life; fi
            return
        fi
        if ((is_trail[$ni])); then lose_life; return; fi
    fi
    # Bounce Y
    nx=$((qx+qdx)); ny=$((qy-qdy)); ni=$((ny*GRID_W+nx))
    if ((nx>0 && nx<GRID_W-1 && ny>0 && ny<GRID_H-1)); then
        if [[ "${grid[$ni]}" == " " ]]; then
            qdy=$((-qdy)); qx=$nx; qy=$ny
            if ((creating && qx==px && qy==py)); then lose_life; fi
            return
        fi
        if ((is_trail[$ni])); then lose_life; return; fi
    fi
    # Reverse both
    qdx=$((-qdx)); qdy=$((-qdy))
    nx=$((qx+qdx)); ny=$((qy+qdy)); ni=$((ny*GRID_W+nx))
    if ((nx>0 && nx<GRID_W-1 && ny>0 && ny<GRID_H-1)); then
        if [[ "${grid[$ni]}" == " " ]]; then
            qx=$nx; qy=$ny
            if ((creating && qx==px && qy==py)); then lose_life; fi
            return
        fi
    fi
    # Stuck - random
    local d
    for d in "1,0" "-1,0" "0,1" "0,-1" "1,1" "-1,1" "1,-1" "-1,-1"; do
        IFS=',' read -r qdx qdy <<< "$d"
        nx=$((qx+qdx)); ny=$((qy+qdy))
        if ((nx>0 && nx<GRID_W-1 && ny>0 && ny<GRID_H-1)); then
            ni=$((ny*GRID_W+nx))
            if [[ "${grid[$ni]}" == " " ]]; then
                qx=$nx; qy=$ny
                if ((creating && qx==px && qy==py)); then lose_life; fi
                return
            fi
        fi
    done
}

# ── Lose life ───────────────────────────────────────────────
lose_life() {
    ((lives--)) || true

    # Remove trail cells
    local i
    for ((i=0; i<GRID_W*GRID_H; i++)); do
        if ((is_trail[$i])); then
            grid[$i]=' '
            is_trail[$i]=0
            ((area_filled>0)) && ((area_filled--))
        fi
    done

    # Restore starting wall cell
    if ((start_wx>=0)); then
        grid[$((start_wy*GRID_W+start_wx))]="$start_wch"
        start_wx=-1
    fi

    # Flash
    printf '\033[?5h'; sleep 0.15; printf '\033[?5l'

    px=$((GRID_W/2)); py=0
    ch_on="${grid[$((py*GRID_W+px))]}"
    pdx=0; pdy=0; creating=0; can_create=0
    need_full=1; need_status=1
    if ((lives<=0)); then game_over=1; fi
}

# ── Title screen ────────────────────────────────────────────
title_screen() {
    clear
    local cx cy
    cx=$((TERM_COLS / 2))
    cy=$((TERM_ROWS / 2 - 6))
    ((cy < 1)) && cy=1

    # Draw title in DEC graphics
    printf '\033[%d;%dH\033(0' $((cy)) $((cx-10))
    printf 'lqqqqqqqqqqqqqqqqqqk'
    printf '\033[%d;%dH' $((cy+1)) $((cx-10))
    printf 'x       \033(B\033[1mMQIX\033[0m\033(0       x'
    printf '\033[%d;%dH' $((cy+2)) $((cx-10))
    printf 'mqqqqqqqqqqqqqqqqqqj'
    printf '\033(B'

    printf '\033[%d;%dH\033[2m' $((cy+4)) $((cx-15))
    printf 'Based on the 1983 VAX original'
    printf '\033[0m'
    printf '\033[%d;%dH\033[2m' $((cy+5)) $((cx-15))
    printf 'Croft & Speight, Univ of Waikato'
    printf '\033[0m'

    printf '\033[%d;%dH' $((cy+7)) $((cx-15))
    printf 'Claim \033[1m%d%%\033[0m of the field to win!' $TARGET_PCT

    printf '\033[%d;%dH\033(0' $((cy+9)) $((cx-10))
    printf 'lqk \033(B= walls     '
    printf '\033[7m\033(0a\033(B\033[0m = claimed'
    printf '\033[%d;%dH\033(0' $((cy+10)) $((cx-10))
    printf '`\033(B   = you       '
    printf '\033[1;5m\033(0`\033(B\033[0m = qix (avoid!)'

    printf '\033[%d;%dH' $((cy+12)) $((cx-15))
    printf '\033[1mSPACE\033[0m = arm draw, then arrows to draw'

    printf '\033[%d;%dH' $((cy+14)) $((cx-12))
    printf '\033[1mPress any key to start\033[0m'

    stty -echo -icanon min 1 time 0 2>/dev/null
    IFS= read -rsn1 _ 2>/dev/null || true
    stty -echo -icanon min 0 time 1 2>/dev/null
    clear
}

# ── End screen ──────────────────────────────────────────────
end_screen() {
    local cx cy i
    cx=$((TERM_COLS / 2))
    cy=$((TERM_ROWS / 2))
    # Reset all lines to normal width (including status lines)
    for ((i=1; i<=GRID_H+2; i++)); do
        printf '\033[%d;1H\033#5\033[K' $i
    done
    printf '\033(B'
    if ((won)); then
        printf '\033[%d;%dH\033[1m*** LEVEL %d COMPLETE ***\033[0m' \
            $((cy-1)) $((cx-12)) $level
    else
        printf '\033[%d;%dH\033[1;7m GAME OVER \033[0m' $((cy-1)) $((cx-5))
    fi
    printf '\033[%d;%dH' $((cy+1)) $((cx-10))
    printf 'Final Score: \033[1m%d\033[0m' $score
    local pct=$((area_filled * 100 / (GRID_W * GRID_H)))
    printf '\033[%d;%dH' $((cy+2)) $((cx-10))
    printf 'Claimed: %d%%' $pct
    printf '\033[%d;%dH\033[2m' $((cy+4)) $((cx-11))
    printf 'Press any key to exit\033[0m'
    stty -echo -icanon min 1 time 0 2>/dev/null
    IFS= read -rsn1 _ 2>/dev/null || true
}

# ── Level up ────────────────────────────────────────────────
next_level() {
    ((level++)) || true
    ((QIX_INTERVAL > 1)) && ((QIX_INTERVAL--)) || true
    won=0; game_over=0
    init_grid
}

# ── Main loop ───────────────────────────────────────────────
game_loop() {
    stty -echo -icanon min 0 time 1 2>/dev/null
    init_grid
    while ((!game_over)); do
        opx=$px; opy=$py; oqx=$qx; oqy=$qy

        read_key
        if ((game_over)); then break; fi

        # Player movement — every frame when creating or have direction
        if ((creating || pdx!=0 || pdy!=0)); then
            move_player
        fi
        if ((game_over)); then break; fi

        # Qix
        if ((frame % QIX_INTERVAL == 0)); then move_qix; fi
        if ((game_over)); then break; fi

        # Catch position swap (both moved through each other)
        if ((creating && qx==px && qy==py)); then lose_life; fi
        if ((game_over)); then break; fi

        # Render
        if ((need_full)); then render_full; else render_delta; fi
        if ((need_status)); then render_status; fi

        ((frame++)) || true
    done
}

# ── Entry point ─────────────────────────────────────────────
main() {
    setup_term
    title_screen
    while true; do
        game_loop
        if ((won)); then end_screen; next_level; else break; fi
    done
    end_screen
}

main "$@"
