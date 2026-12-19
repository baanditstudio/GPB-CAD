//! Map the shared SHX pen interpreter's neutral strokes into CAD geometry.
use super::{ShxFont, ShxGlyph, ShxKind};
use cadcraft_geom::Vec2;

impl craft_shx::program::Font for ShxFont {
    fn kind(&self) -> ShxKind {
        self.kind
    }
    fn dual(&self) -> bool {
        self.dual
    }
    fn above(&self) -> f64 {
        self.above
    }
    fn char_width(&self) -> f64 {
        self.char_width
    }
    fn program(&self, number: u16) -> Option<&[u8]> {
        ShxFont::program(self, number)
    }
}

pub(super) fn outline(font: &ShxFont, number: u16, vertical: bool) -> Result<ShxGlyph, craft_shx::program::Broken> {
    let glyph = if let Some(patched) = font.program(number).and_then(|p| normalize_pen_up_arcs(p, font.kind, vertical)) {
        let patched_font = PatchedFont { font, number, patched: &patched };
        craft_shx::program::outline(&patched_font, number, vertical)?
    } else {
        craft_shx::program::outline(font, number, vertical)?
    };
    Ok(ShxGlyph {
        strokes: glyph.strokes.into_iter().map(|stroke| stroke.into_iter().map(|p| Vec2::new(p.x, p.y)).collect()).collect(),
        advance: Vec2::new(glyph.advance.x, glyph.advance.y),
    })
}

struct PatchedFont<'a> {
    font: &'a ShxFont,
    number: u16,
    patched: &'a [u8],
}

impl craft_shx::program::Font for PatchedFont<'_> {
    fn kind(&self) -> ShxKind {
        self.font.kind
    }
    fn dual(&self) -> bool {
        self.font.dual
    }
    fn above(&self) -> f64 {
        self.font.above
    }
    fn char_width(&self) -> f64 {
        self.font.char_width
    }
    fn program(&self, number: u16) -> Option<&[u8]> {
        if number == self.number { Some(self.patched) } else { ShxFont::program(self.font, number) }
    }
}

/// Length in bytes of an SHX opcode (including the opcode byte itself) starting at `prog[i]`.
fn opcode_len(prog: &[u8], i: usize, kind: ShxKind) -> usize {
    let op = prog[i];
    match op {
        0 | 1 | 2 | 5 | 6 | 14 => 1,
        3 | 4 => 2.min(prog.len() - i),
        7 => match kind {
            ShxKind::Unifont => 3.min(prog.len() - i),
            ShxKind::BigFont if prog.get(i + 1) == Some(&0) => 7.min(prog.len() - i),
            ShxKind::BigFont => 3.min(prog.len() - i),
            ShxKind::Shapes => 2.min(prog.len() - i),
        },
        8 | 10 => 3.min(prog.len() - i),
        12 => 4.min(prog.len() - i),
        11 => 6.min(prog.len() - i),
        9 => {
            let mut j = i + 1;
            while j + 1 < prog.len() {
                let (dx, dy) = (prog[j], prog[j + 1]);
                j += 2;
                if dx == 0 && dy == 0 {
                    break;
                }
            }
            j - i
        }
        13 => {
            let mut j = i + 1;
            while j + 1 < prog.len() {
                let (dx, dy) = (prog[j], prog[j + 1]);
                j += 2;
                if dx == 0 && dy == 0 {
                    break;
                }
                if j < prog.len() {
                    j += 1;
                }
            }
            j - i
        }
        _ => 1,
    }
}

/// AutoCAD draws SHX arc opcodes (10, 11, 12, 13) even when the pen was lifted for positioning
/// beforehand (used by Thai SHX fonts such as `Cordia.shx` for `ส`, `ศ`, `ฅ` and `ANGSANA.SHX`
/// for `ฅ`, `ฒ`, `ด`, `ต`, `ศ`). Wrap any pen-up arc with Pen Down (1) / Pen Up (2) so
/// `craft-shx` emits the arc strokes without disturbing subsequent pen-up moves.
fn normalize_pen_up_arcs(prog: &[u8], kind: ShxKind, vertical: bool) -> Option<Vec<u8>> {
    let mut i = 0;
    let mut pen_down = true;
    let mut skip_next = false;
    let mut out: Option<Vec<u8>> = None;

    while i < prog.len() {
        let op = prog[i];
        let len = opcode_len(prog, i, kind);
        let skipped = skip_next && !vertical;
        skip_next = false;

        if op == 0 {
            if let Some(buf) = &mut out {
                buf.extend_from_slice(&prog[i..i + len]);
            }
            break;
        }
        if op == 14 {
            skip_next = true;
            if let Some(buf) = &mut out {
                buf.push(op);
            }
            i += len;
            continue;
        }
        if !skipped {
            match op {
                1 => pen_down = true,
                2 => pen_down = false,
                10 | 11 | 12 | 13 if !pen_down => {
                    let buf = out.get_or_insert_with(|| prog[..i].to_vec());
                    buf.push(1);
                    buf.extend_from_slice(&prog[i..i + len]);
                    buf.push(2);
                    i += len;
                    continue;
                }
                _ => {}
            }
        }
        if let Some(buf) = &mut out {
            buf.extend_from_slice(&prog[i..i + len]);
        }
        i += len;
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pen_up_bulge_arc_is_wrapped_with_pen_down_and_up() {
        // Exact tail sequence from Thai `ส` (U+0E2A) in Cordia.shx:
        // pen-up, move (+8,+4), bulge arc (+6,+9,15), pen-up, move (+4,-24), end.
        let prog = [2, 8, 8, 4, 12, 6, 9, 15, 2, 8, 4, 232, 0];
        let patched = normalize_pen_up_arcs(&prog, ShxKind::Unifont, false).expect("should wrap pen-up bulge arc");
        assert_eq!(patched, vec![2, 8, 8, 4, 1, 12, 6, 9, 15, 2, 2, 8, 4, 232, 0]);
    }

    #[test]
    fn pen_down_bulge_arc_needs_no_patching() {
        let prog = [1, 12, 6, 9, 15, 2, 0];
        assert!(normalize_pen_up_arcs(&prog, ShxKind::Unifont, false).is_none());
    }
}

