//! Render verified ownership at mailbox and codec boundaries.

use std::collections::BTreeSet;

use hew_sir::{SemModule, SemTerminator};
use serde::Serialize;

#[derive(Serialize, PartialEq, Eq, PartialOrd, Ord)]
struct Entry {
    offset: u32,
    detail: Detail,
}

#[derive(Serialize, PartialEq, Eq, PartialOrd, Ord)]
enum Detail {
    Codec {
        direction: &'static str,
        format: String,
        ty: String,
        planned_types: usize,
    },
    CodecPlan {
        ty: String,
        key: String,
        tag: u64,
        flags: u32,
    },
    Send {
        index: usize,
        ty: String,
        action: &'static str,
        preparation: &'static str,
    },
}

#[derive(Serialize)]
struct Presentation<'a> {
    filename: &'a str,
    source: &'a str,
    entries: BTreeSet<Entry>,
}

pub fn print(
    module: &SemModule,
    boundary_sends: &[hew_compile::PhysicalBoundarySend],
    path: &str,
    source: &str,
) {
    let mut entries = BTreeSet::new();
    for function in &module.functions {
        for block in &function.blocks {
            codec_entries(module, block, &mut entries);
        }
    }
    for send in boundary_sends {
        if send.file != 0 {
            continue;
        }
        entries.insert(Entry {
            offset: send.offset,
            detail: Detail::Send {
                index: send.index,
                ty: send.ty.clone(),
                action: send.action,
                preparation: send.preparation,
            },
        });
    }
    if !entries.is_empty() {
        let input = serde_json::to_string(&Presentation {
            filename: path,
            source,
            entries,
        })
        .expect("ownership presentation is serializable");
        print!("{}", crate::diagnostic::render_ownership(&input));
    }
}

fn codec_entries(module: &SemModule, block: &hew_sir::SemBlock, entries: &mut BTreeSet<Entry>) {
    let SemTerminator::WireCodec { codec, plan, .. } = &block.terminator else {
        return;
    };
    let Some(offset) = module.debug.site_offset(&block.terminator_provenance) else {
        return;
    };
    let direction = if codec.is_serialize() {
        "encode"
    } else {
        "decode"
    };
    entries.insert(Entry {
        offset,
        detail: Detail::Codec {
            direction,
            format: format!("{:?}", codec.format),
            ty: plan.root.user_facing().to_string(),
            planned_types: plan.plans.len(),
        },
    });
    for planned in plan.plans.values() {
        let (hew_sir::SemWireKind::Record {
            table: Some(table), ..
        }
        | hew_sir::SemWireKind::Enum { table, .. }) = &planned.kind
        else {
            continue;
        };
        for member in &table.members {
            entries.insert(Entry {
                offset,
                detail: Detail::CodecPlan {
                    ty: planned.ty.user_facing().to_string(),
                    key: member.key.clone(),
                    tag: member.tag,
                    flags: member.flags,
                },
            });
        }
    }
}
