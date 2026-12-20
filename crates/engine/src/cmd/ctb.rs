//! AutoCAD binary/text colour-dependent plot style table (`.ctb`) reader.
//!
//! AutoCAD `.ctb` files begin with a header (`PIAFILEVERSION_2.0,CTBVER1,compress\r\n`, followed
//! by `pmzlibcodec`, checksum and lengths, then a zlib-compressed INI-like text body). Uncompressed
//! `.ctb` text bodies are also accepted.

use cadcraft_color::Rgb;
use cadcraft_doc::{EndStyle, FillStyle, JoinStyle, PlotStyle, PlotStyleKind, PlotStyleTable};
use std::collections::HashMap;

/// Maximum decompressed size of a `.ctb` text body (4 MiB).
const MAX_DECOMPRESSED: usize = 4 << 20;

/// Decode an AutoCAD `.ctb` file (compressed or plain text) into a [`PlotStyleTable`].
pub fn read_autocad_ctb(bytes: &[u8], name: &str) -> Result<PlotStyleTable, String> {
    let text = decode_ctb_text(bytes)?;
    parse_ctb_text(&text, name)
}

fn decode_ctb_text(bytes: &[u8]) -> Result<String, String> {
    if bytes.is_empty() {
        return Err("empty .ctb file".into());
    }
    // Compressed AutoCAD PIA CTB files carry a zlib stream starting at byte 0x78 after the header.
    if bytes.starts_with(b"PIAFILEVERSION") {
        let header_end = bytes.windows(11).position(|w| w == b"pmzlibcodec").map(|p| p + 11).unwrap_or(0);
        if let Some(rel) = bytes[header_end..].iter().position(|&b| b == 0x78) {
            let start = header_end + rel;
            let raw = miniz_oxide::inflate::decompress_to_vec_zlib_with_limit(&bytes[start..], MAX_DECOMPRESSED)
                .map_err(|e| format!("invalid compressed .ctb stream: {e:?}"))?;
            return Ok(decode_latin1_or_utf8(&raw));
        }
    }
    // Uncompressed CTB text fallback.
    let text = decode_latin1_or_utf8(bytes);
    if text.contains("plot_style{") {
        Ok(text)
    } else {
        Err("not a recognised AutoCAD .ctb file".into())
    }
}

fn decode_latin1_or_utf8(bytes: &[u8]) -> String {
    match std::str::from_utf8(bytes) {
        Ok(s) => s.to_string(),
        Err(_) => bytes.iter().map(|&b| char::from(b)).collect(),
    }
}

fn parse_ctb_text(text: &str, name: &str) -> Result<PlotStyleTable, String> {
    let mut table_description = String::new();
    let mut lineweight_table: HashMap<usize, u16> = HashMap::new();
    let mut raw_styles: Vec<(usize, HashMap<String, String>)> = Vec::new();

    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Section {
        Top,
        PlotStyleList,
        PlotStyleEntry(usize),
        LineweightTable,
        Other,
    }

    let mut section = Section::Top;
    let mut other_depth: usize = 0;
    let mut cur_entry: HashMap<String, String> = HashMap::new();

    for raw_line in text.lines() {
        let line = raw_line.trim();
        if line.is_empty() {
            continue;
        }
        match section {
            Section::Top => {
                if line == "plot_style{" {
                    section = Section::PlotStyleList;
                } else if line == "custom_lineweight_table{" {
                    section = Section::LineweightTable;
                } else if line.ends_with('{') {
                    section = Section::Other;
                    other_depth = 1;
                } else if let Some(val) = line.strip_prefix("description=") {
                    table_description = val.trim_start_matches('"').trim().to_string();
                }
            }
            Section::Other => {
                if line.ends_with('{') {
                    other_depth += 1;
                } else if line == "}" {
                    other_depth = other_depth.saturating_sub(1);
                    if other_depth == 0 {
                        section = Section::Top;
                    }
                }
            }
            Section::LineweightTable => {
                if line == "}" {
                    section = Section::Top;
                } else if let Some((k, v)) = line.split_once('=')
                    && let (Ok(idx), Ok(mm)) = (k.trim().parse::<usize>(), v.trim().parse::<f64>())
                    && mm.is_finite()
                    && mm >= 0.0
                {
                    let hundredths = (mm * 100.0).round().clamp(0.0, 211.0) as u16;
                    lineweight_table.insert(idx, hundredths);
                }
            }
            Section::PlotStyleList => {
                if line == "}" {
                    section = Section::Top;
                } else if let Some(idx_str) = line.strip_suffix('{')
                    && let Ok(idx) = idx_str.trim().parse::<usize>()
                {
                    cur_entry.clear();
                    section = Section::PlotStyleEntry(idx);
                }
            }
            Section::PlotStyleEntry(idx) => {
                if line == "}" {
                    raw_styles.push((idx, std::mem::take(&mut cur_entry)));
                    section = Section::PlotStyleList;
                } else if let Some((k, v)) = line.split_once('=') {
                    cur_entry.insert(k.trim().to_string(), v.trim().to_string());
                }
            }
        }
    }

    if raw_styles.is_empty() {
        return Err("no plot_style entries found in .ctb file".into());
    }

    raw_styles.sort_by_key(|(idx, _)| *idx);
    let mut by_aci: HashMap<u8, PlotStyle> = HashMap::with_capacity(255);
    for (idx, kv) in raw_styles {
        let Some(aci) = u8::try_from(idx + 1).ok().filter(|&n| n >= 1) else {
            continue;
        };
        let label = format!("Color_{aci}");
        let mut style = PlotStyle::object(&label);
        if let Some(desc) = kv.get("description") {
            let d = desc.trim_start_matches('"').trim();
            if !d.is_empty() {
                style.description = d.to_string();
            }
        }
        let policy = kv.get("color_policy").and_then(|s| s.parse::<u32>().ok()).unwrap_or(0);
        // Bit 2 (4) of color_policy indicates an explicit colour override; otherwise use object colour.
        if (policy & 4) != 0
            && let Some(raw_color) = kv.get("color").and_then(|s| s.parse::<i64>().ok())
        {
            let u = (raw_color as u64) & 0xFFFF_FFFF;
            let r = ((u >> 16) & 0xFF) as u8;
            let g = ((u >> 8) & 0xFF) as u8;
            let b = (u & 0xFF) as u8;
            style.color = Some(Rgb(r, g, b));
        }
        if (policy & 2) != 0 {
            style.grayscale = true;
        }
        if let Some(scr) = kv.get("screen").and_then(|s| s.parse::<u8>().ok()) {
            style.screening = scr.min(100);
        }
        if let Some(lw) = kv.get("lineweight").and_then(|s| s.parse::<usize>().ok())
            && lw > 0
            && let Some(&hundredths) = lineweight_table.get(&(lw - 1))
        {
            style.lineweight = Some(hundredths);
        }
        style.end = match kv.get("end_style").and_then(|s| s.parse::<u32>().ok()) {
            Some(0) => EndStyle::Butt,
            Some(1) => EndStyle::Square,
            Some(2) => EndStyle::Round,
            Some(3) => EndStyle::Diamond,
            _ => EndStyle::Object,
        };
        style.join = match kv.get("join_style").and_then(|s| s.parse::<u32>().ok()) {
            Some(0) => JoinStyle::Miter,
            Some(1) => JoinStyle::Bevel,
            Some(2) => JoinStyle::Round,
            Some(3) => JoinStyle::Diamond,
            _ => JoinStyle::Object,
        };
        style.fill = match kv.get("fill_style").and_then(|s| s.parse::<u32>().ok()) {
            Some(64) => FillStyle::Solid,
            Some(65) => FillStyle::Checkerboard,
            Some(66) => FillStyle::Crosshatch,
            Some(67) => FillStyle::Diamonds,
            Some(68) => FillStyle::HorizontalBars,
            Some(69) => FillStyle::SlantLeft,
            Some(70) => FillStyle::SlantRight,
            Some(71) => FillStyle::SquareDots,
            Some(72) => FillStyle::VerticalBars,
            _ => FillStyle::Object,
        };
        by_aci.insert(aci, style);
    }

    let styles = (1..=255u8).map(|aci| by_aci.remove(&aci).unwrap_or_else(|| PlotStyle::object(&format!("Color_{aci}")))).collect();
    Ok(PlotStyleTable {
        name: name.to_string(),
        description: table_description,
        kind: PlotStyleKind::ColorDependent,
        styles,
    }
    .sanitized())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_compressed_autocad_ctb() {
        let body = concat!(
            "description=\"Sample\n",
            "plot_style{\n",
            " 0{\n",
            "  color=-1023410176\n",
            "  color_policy=5\n",
            "  screen=100\n",
            "  lineweight=2\n",
            "  end_style=4\n",
            "  join_style=5\n",
            "  fill_style=73\n",
            " }\n",
            " 1{\n",
            "  color=-1006632961\n",
            "  color_policy=1\n",
            "  screen=50\n",
            "  lineweight=1\n",
            " }\n",
            "}\n",
            "custom_lineweight_table{\n",
            " 0=0.13\n",
            " 1=0.25\n",
            "}\n",
        );
        let mut bytes = b"PIAFILEVERSION_2.0,CTBVER1,compress\r\npmzlibcodec\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00".to_vec();
        bytes.extend_from_slice(&miniz_oxide::deflate::compress_to_vec_zlib(body.as_bytes(), 6));

        let table = read_autocad_ctb(&bytes, "test.ctb").expect("read ctb");
        assert_eq!(table.name, "test.ctb");
        assert_eq!(table.description, "Sample");
        assert_eq!(table.styles.len(), 255);
        assert_eq!(table.styles[0].color, Some(Rgb(0, 0, 0)));
        assert_eq!(table.styles[0].lineweight, Some(25));
        assert_eq!(table.styles[1].color, None);
        assert_eq!(table.styles[1].screening, 50);
        assert_eq!(table.styles[1].lineweight, Some(13));
    }
}
