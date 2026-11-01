/*****************************************************************************/
/*                                                                           */
/*                                  hover.rs                                 */
/*                                                                           */
/*            What the model already knows, rendered as Markdown             */
/*                                                                           */
/*                                                                           */
/* Copyright (c) 2026 Tomasz Sterna (smokku)                                 */
/*                                                                           */
/* Permission to use, copy, modify, and/or distribute this software for any  */
/* purpose with or without fee is hereby granted.                            */
/*                                                                           */
/* THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES  */
/* WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF          */
/* MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR   */
/* ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES    */
/* WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN     */
/* ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF   */
/* OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.            */
/*                                                                           */
/*****************************************************************************/

//! Hover: the facts the model already holds, rendered once, here.
//!
//! Every number, name and span comes from [`crate::Analysis`]; nothing is
//! re-derived from source text and nothing is guessed. A position the model
//! holds no fact about returns `None` rather than a sentence that sounds like
//! one — an editor that shows a plausible wrong width is worse than one that
//! shows nothing (`plans/07-lsp-tooling.md` decision 7).
//!
//! Five kinds of position answer, in this order: a name the symbol table
//! knows, a `.field` step, a `:sizeof` or `:offsetof` query, a native
//! mnemonic, and a statement inside a function body. A hover on `main` says
//! which machine the *build* stated it is entered on, because that is the
//! fact an annotation there is checked against and it is not in the source at
//! all.

use std::fmt::Write as _;

use crate::ast::{ItemKind, MetadataQueryKind, StatementKind, StmtId, WidthAnnotationKind};
use crate::isa::RegisterWidth;
use crate::op::{
    AxisExit, AxisState, EmulationExit, EmulationState, ExitContract, ModeState, Operand,
};
use crate::resolve::Resolver;
use crate::semantic::{CallFlow, FlowInput, FlowOutput, FunctionInfo};
use crate::source::{FileId, Span};
use crate::symbol::{AddressSize, LayoutId, SymbolId, SymbolKind};
use crate::value::KExpr;
use crate::width::{Axis, Bridge, BridgeAnchor};
use crate::{Analysis, AnalyzedUnit};

use super::context::{Context, at};

/// What an editor shows for one position.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hover {
    /// Markdown, produced here and nowhere else.
    pub markdown: String,
    /// The construct the hover is about, which the editor highlights.
    pub span: Span,
}

/// What the model holds at `offset`, as Markdown.
pub fn hover(analysis: &Analysis, file: FileId, offset: u32) -> Option<Hover> {
    let context = at(analysis, file, offset)?;
    // Whitespace between tokens is not a construct, so it is not a question.
    if !context.on_token() {
        return None;
    }
    symbol_hover(analysis, &context)
        .or_else(|| field_hover(&context))
        .or_else(|| metadata_hover(&context))
        .or_else(|| instruction_hover(&context))
        .or_else(|| if_hover(&context))
        .or_else(|| keyword_hover(&context))
        .or_else(|| statement_hover(&context))
}

/// A condition in its K816 spelling, from what it means.
fn spell_condition(condition: crate::ast::BranchConditionKind) -> String {
    use crate::ast::{BranchConditionKind as K, ComparisonKind as C, FlagTestSpelling};
    match condition {
        K::Comparison(comparison) => match comparison {
            C::Less => "<",
            C::GreaterEqual => ">=",
            C::Equal => "==",
            C::NotEqual => "!=",
            C::Negative => "<0",
            C::NotNegative => ">=0",
            C::Greater => ">",
            C::LessEqual => "<=",
            C::OverflowSet => "<<=",
            C::OverflowClear => ">>=",
        }
        .to_owned(),
        K::Flag {
            flag,
            set,
            spelling,
        } => {
            let letter = flag_letter(flag);
            match (spelling, set) {
                (FlagTestSpelling::Bare, true) => format!("{letter}?"),
                (FlagTestSpelling::Bare, false) => format!("!{letter}?"),
                (FlagTestSpelling::Signed, true) => format!("{letter}+?"),
                (FlagTestSpelling::Signed, false) => format!("{letter}-?"),
                (FlagTestSpelling::Letter, true) => letter.to_owned(),
                (FlagTestSpelling::Letter, false) => format!("!{letter}"),
            }
        }
    }
}

/// What `when`, `continue` and `unroll` do, on the keyword
/// (`plans/18-conditions.md`): the instructions a `when` costs, where a
/// `continue` goes, and how many copies an `unroll` writes.
fn keyword_hover(context: &Context<'_>) -> Option<Hover> {
    let statement = context.statement_at_keyword(|statement| match &statement.kind {
        StatementKind::Conditional(conditional) => conditional
            .arm
            .as_ref()
            .filter(|arm| !arm.values.is_empty())
            .map(|arm| arm.keyword),
        StatementKind::Continue => Some(statement.span),
        StatementKind::Unroll(unroll) => Some(unroll.keyword),
        _ => None,
    })?;
    let (span, markdown) = match &statement.kind {
        StatementKind::Conditional(conditional) => {
            let arm = conditional.arm.as_ref()?;
            let (register, compare) = match arm.register.kind {
                crate::ast::RegisterKind::X => ("`x`", "CPX"),
                crate::ast::RegisterKind::Y => ("`y`", "CPY"),
                _ => ("the accumulator", "CMP"),
            };
            let values = arm.values.len();
            let plural = |count: usize, one: &str, many: &str| {
                if count == 1 {
                    format!("one {one}")
                } else {
                    format!("{count} {many}")
                }
            };
            (
                arm.keyword,
                format!(
                    "`when` compares {register} with each value in order and runs the first arm                      that matches, or the `else` when none does; arms do not fall through.

                     {} (`{compare}`) and {}, one of each per value, and a jump past the rest                      from each arm with one after it: the `if … else if …` ladder it stands for.",
                    plural(values, "compare", "compares"),
                    plural(values, "branch", "branches"),
                ),
            )
        }
        StatementKind::Continue => (
            statement.span,
            "`continue` goes to the loop's test: the `while`'s compare or step, then its              branch. In an `always` loop that is the back edge, as `repeat`; in a `never`              loop the end, as `break`."
                .to_owned(),
        ),
        StatementKind::Unroll(unroll) => (
            unroll.keyword,
            format!(
                "`unroll` writes its block {} times: no counter, no jump, no register. Each                  copy is compiled as if it were written out, an `inline` used in it expanded                  once per copy.",
                unroll.copies
            ),
        ),
        _ => return None,
    };
    Some(Hover { markdown, span })
}

/// The branch an `if` compiles to, on the keyword: the instruction that
/// skips its block, or that takes its jump (`plans/16-if-statement.md`).
///
/// Read off [`crate::hla::branch`], the function lowering emits from, so the
/// hover names the instruction the listing will show.
fn if_hover(context: &Context<'_>) -> Option<Hover> {
    use crate::hla::{BranchPlan, BranchSense, branch};
    let statement = context.conditional_at_if()?;
    // What a skipping branch goes over: `if != return` is a block too.
    let skipped = match &statement.kind {
        StatementKind::Conditional(conditional) if conditional.returns => "return",
        _ => "block",
    };
    let (keyword, chain, compare, sense, what) = match &statement.kind {
        StatementKind::Conditional(conditional) => (
            conditional.keyword?,
            &conditional.condition,
            conditional.compare,
            BranchSense::Skip,
            if conditional.returns {
                "returns when the condition holds"
            } else if conditional.otherwise.is_some() {
                "runs its block when the condition holds and the `else` block otherwise"
            } else {
                "runs its block when the condition holds"
            },
        ),
        StatementKind::ConditionalJump(jump) => (
            jump.keyword?,
            &jump.condition,
            jump.compare,
            BranchSense::Take,
            match jump.jump.kind {
                StatementKind::Break => "leaves the loop when the condition holds",
                StatementKind::Repeat => {
                    "goes back to the top of the loop when the condition holds"
                }
                StatementKind::Continue => "goes to the loop's test when the condition holds",
                _ => "jumps when the condition holds",
            },
        ),
        _ => return None,
    };
    let name = |mnemonic: crate::isa::Mnemonic| format!("`{}`", mnemonic.ca65().to_uppercase());
    let instructions = |kind, sense| match branch(kind, sense) {
        BranchPlan::Single(mnemonic) => name(mnemonic),
        BranchPlan::Pair(first, second) => format!(
            "{} and {} — two branches, because the 65816 has no single one for it",
            name(first),
            name(second)
        ),
        BranchPlan::Guarded { over, take } => format!(
            "{} guarded by {} over it — two branches, because the 65816 has no single one \
             for it",
            name(take),
            name(over)
        ),
    };
    let mut out = String::new();
    match chain.operator {
        None => {
            let written = spell_condition(chain.first().kind);
            let _ = writeln!(out, "`if {written}` {what}.");
            if compare.is_some() {
                let _ = writeln!(
                    out,
                    "\nThe compare written in the `if` runs first and sets the flags it tests."
                );
            }
            let verb = match sense {
                BranchSense::Skip => format!("skips the {skipped} with"),
                BranchSense::Take => "branches with".to_owned(),
            };
            let _ = writeln!(
                out,
                "\nK816 {verb} {}.",
                instructions(chain.first().kind, sense)
            );
        }
        // A chain: one branch per element, each named with where it goes
        // (`plans/18-conditions.md` decision 1).
        Some(operator) => {
            let spelled: Vec<String> = chain
                .elements
                .iter()
                .map(|element| spell_condition(element.condition.kind))
                .collect();
            let joiner = match operator {
                crate::ast::ChainOperator::Any => " | ",
                crate::ast::ChainOperator::All => " & ",
            };
            let holds = match operator {
                crate::ast::ChainOperator::Any => "when any condition holds",
                crate::ast::ChainOperator::All => "when every condition holds",
            };
            let _ = writeln!(
                out,
                "`if {}` {}: {holds}.",
                spelled.join(joiner),
                what.trim_end_matches(" when the condition holds")
            );
            let last = chain.elements.len() - 1;
            for (index, element) in chain.elements.iter().enumerate() {
                use crate::ast::ChainOperator::{All, Any};
                let (element_sense, lands) = match (operator, sense, index < last) {
                    (Any, BranchSense::Skip, true) => {
                        (BranchSense::Take, format!("to the {skipped}"))
                    }
                    (Any, BranchSense::Skip, false) => {
                        (BranchSense::Skip, format!("past the {skipped}"))
                    }
                    (All, BranchSense::Skip, _) => {
                        (BranchSense::Skip, format!("past the {skipped}"))
                    }
                    (Any, BranchSense::Take, _) => (BranchSense::Take, "to the target".to_owned()),
                    (All, BranchSense::Take, true) => {
                        (BranchSense::Skip, "over the last branch".to_owned())
                    }
                    (All, BranchSense::Take, false) => {
                        (BranchSense::Take, "to the target".to_owned())
                    }
                };
                let slot = if element.slot.is_some() || (index == 0 && compare.is_some()) {
                    " after its own compare or step"
                } else {
                    ""
                };
                let _ = writeln!(
                    out,
                    "\n`{}`: {} {lands}{slot}.",
                    spelled[index],
                    instructions(element.condition.kind, element_sense)
                );
            }
        }
    }
    Some(Hover {
        markdown: out,
        span: keyword,
    })
}

// ---------------------------------------------------------------------------
// Symbols
// ---------------------------------------------------------------------------

fn symbol_hover(analysis: &Analysis, context: &Context<'_>) -> Option<Hover> {
    let id = context.symbol()?;
    let unit = context.unit;
    let symbol = unit.model.symbols.symbol(id);
    let span = context.name_span()?;

    let mut out = format!("`{}` — {}\n", symbol.name, symbol.kind.describe());
    if symbol.imported {
        // Which of the two it is, because they are different answers: one
        // sends the reader to a body in this program, and the other says
        // there is no body here to go to.
        out.push_str(
            match analysis
                .linkage
                .definition(&symbol.name)
                .map(|found| found.origin)
            {
                Some(crate::linkage::Origin::Declared) => {
                    "\nDeclared `extern`: another object provides it, and ld65 \
                     resolves it. The contract above is what the declaration \
                     promises, and nothing checked it.\n"
                }
                _ => "\nDefined by another unit of this program.\n",
            },
        );
    }

    match symbol.kind {
        SymbolKind::Const { value, size } => {
            match value {
                // A negative constant is shown as the number it was written
                // as; its 32-bit pattern is no width any use of it has.
                Some(value) if (value as i32) < 0 => {
                    let _ = writeln!(out, "\nValue `{}`.", value as i32);
                }
                Some(value) => {
                    let _ = writeln!(out, "\nValue `${value:04X}` ({value}).");
                }
                None => out.push_str("\nValue resolved by the linker (`extern const`).\n"),
            }
            match size {
                Some(width) => {
                    let _ = writeln!(
                        out,
                        "\nDeclared `{}`: linked at that size, used at the width of each use.",
                        type_width(width)
                    );
                }
                None => out.push_str("\nNo size: each use gives it the width it needs.\n"),
            }
        }
        SymbolKind::Var {
            address,
            size,
            width,
            element,
            repeat,
            layout,
        } => {
            match address {
                Some(address) => {
                    let _ = writeln!(out, "\nAt `${address:04X}`, {}.", address_size(size));
                }
                None => {
                    let _ = writeln!(out, "\nAllocated by ld65, {}.", address_size(size));
                }
            }
            if let Some(width) = width {
                let _ = writeln!(out, "\nDeclared `{}`.", type_width(width));
            }
            let _ = writeln!(out, "\nOne element is {element} byte(s).");
            if let Some(repeat) = repeat {
                let _ = writeln!(out, "\n`* {repeat}` — {repeat} elements.");
            }
            let total = element * repeat.unwrap_or(1);
            if let Some(address) = address
                && total > 1
            {
                let _ = writeln!(
                    out,
                    "\nOccupies `${address:04X}..${:04X}` — {total} byte(s).",
                    address + total
                );
            }
            if let Some(reservation) = unit
                .model
                .reservations
                .values()
                .find(|reservation| reservation.symbol == id)
            {
                let _ = writeln!(
                    out,
                    "\nReserves {} byte(s){}.",
                    reservation.bytes,
                    if reservation.direct_page {
                        " in the direct-page pool"
                    } else {
                        ""
                    }
                );
            }
            if let Some(layout) = layout {
                out.push_str(&layout_fields(unit, layout));
            }
        }
        SymbolKind::AbstractVar { layout } => {
            out.push_str("\nNo storage: it answers `:sizeof` and `:offsetof` and nothing else.\n");
            let _ = writeln!(
                out,
                "\nSize: {}.",
                bytes(unit.model.symbols.layout(layout).size)
            );
            out.push_str(&layout_fields(unit, layout));
        }
        SymbolKind::Label { size, .. } | SymbolKind::DataLabel { size } => {
            let _ = writeln!(out, "\nAn address ld65 places, {}.", address_size(size));
            if let Some(owner) = symbol.scope {
                let _ = writeln!(out, "\nScoped to `{}`.", unit.model.symbols.name(owner));
            }
        }
        SymbolKind::Alias { immediate } => {
            let _ = writeln!(
                out,
                "\nBound at each use site to the argument written in its position — {}.",
                if immediate {
                    "`#name`, so it stands for a value"
                } else {
                    "a bare name, so it stands for a place"
                }
            );
        }
        SymbolKind::Inline | SymbolKind::Function { .. } => {
            out.push_str(&function_facts(analysis, unit, id, &symbol.kind));
        }
    }

    Some(Hover {
        markdown: out,
        span,
    })
}

/// `1 byte`, `4 bytes`.
fn bytes(count: u32) -> String {
    if count == 1 {
        "1 byte".to_owned()
    } else {
        format!("{count} bytes")
    }
}

/// A sentence fragment as a sentence.
fn capitalize(text: &str) -> String {
    let mut characters = text.chars();
    match characters.next() {
        Some(first) => first.to_uppercase().collect::<String>() + characters.as_str(),
        None => String::new(),
    }
}

fn address_size(size: AddressSize) -> &'static str {
    match size {
        AddressSize::DirectPage => "one operand byte (direct page)",
        AddressSize::Absolute => "two operand bytes (absolute)",
        AddressSize::Long => "three operand bytes (long)",
    }
}

fn type_width(width: crate::symbol::DataWidth) -> &'static str {
    match width {
        crate::symbol::DataWidth::Byte => ":byte",
        crate::symbol::DataWidth::Word => ":word",
        crate::symbol::DataWidth::Far => ":far",
    }
}

fn layout_fields(unit: &AnalyzedUnit, layout: LayoutId) -> String {
    let fields = &unit.model.symbols.layout(layout).fields;
    if fields.is_empty() {
        return String::new();
    }
    let mut out = String::from("\nFields:\n\n");
    for field in fields {
        let repeat = if field.count > 1 {
            format!(" ×{}", field.count)
        } else {
            String::new()
        };
        let _ = writeln!(out, "- `.{}` at `+{}`{repeat}", field.name, field.offset);
    }
    out
}

/// A code section's facts: its convention, what it declares, and what the
/// model inferred about the widths a caller may believe afterwards.
fn function_facts(
    analysis: &Analysis,
    unit: &AnalyzedUnit,
    id: SymbolId,
    kind: &SymbolKind,
) -> String {
    let mut out = String::new();
    let info = unit.model.functions.iter().find(|info| info.symbol == id);
    // Which of the four section keywords was written. The model keeps the
    // program it walked, so this is a fact it holds rather than a second
    // reading of the source.
    if let Some(declaration) = info
        .and_then(|info| unit.program().items.get(info.item_index))
        .and_then(|item| match &item.kind {
            ItemKind::Func(function) => Some(function),
            _ => None,
        })
    {
        let _ = writeln!(out, "\nWritten `{}`.", section_keyword(declaration));
    }
    if kind.is_far_function() {
        out.push_str("\n`far` — called with `JSL`, returns with `RTL`.\n");
    }

    if let Some(entry) = info.and_then(|info| info.entry) {
        // The one fact that is not in the source: what the build says the
        // machine is doing when this section gets control.
        let environment = analysis.linkage.environment();
        let _ = writeln!(
            out,
            "\n**{}.** {} — so the build states what machine it is entered on, and states \
             `{}`. That is what a width annotation here is checked against.",
            capitalize(entry.describe()),
            capitalize(entry.caller()),
            describe_environment(environment.state()),
        );
    }

    if let Some(contract) = declared_contract(unit, id) {
        let _ = writeln!(out, "\nDeclares `{contract}`.");
    }
    if let Some(flow) = unit.model.contracts.get(&id) {
        let _ = writeln!(out, "\nRegister flow `{}`.", describe_flow(unit, flow));
    }
    if let Some(info) = info {
        out.push_str(&exit_facts(info));
    }
    out
}

/// The section keyword the declaration was written with.
fn section_keyword(declaration: &crate::ast::Function) -> String {
    use crate::ast::FunctionKind;
    let keyword = match declaration.kind {
        FunctionKind::Func => "func",
        // `naked` keeps the address and drops the automatic return.
        FunctionKind::Naked => "naked",
        // `inline` has no address at all: it is expanded, never called.
        FunctionKind::Inline => "inline",
        // The legacy bare `main { … }`, with no section keyword.
        FunctionKind::Main => "main",
    };
    if declaration.is_far {
        format!("far {keyword}")
    } else {
        keyword.to_owned()
    }
}

/// The `@a8 @i16` a section's declaration wrote, as written.
fn declared_contract(unit: &AnalyzedUnit, id: SymbolId) -> Option<String> {
    let analysis = unit.model.widths.get(&id)?;
    let mut parts = Vec::new();
    if let AxisState::Known(width) = analysis.entry.a {
        parts.push(Axis::Accumulator.annotation(width));
    }
    if let AxisState::Known(width) = analysis.entry.i {
        parts.push(Axis::Index.annotation(width));
    }
    (!parts.is_empty()).then(|| parts.join(" "))
}

fn exit_facts(info: &FunctionInfo) -> String {
    let mut out = format!("\nOn return: {}.\n", describe_exit(info.exit));
    if info.exit_is_assumed {
        out.push_str(
            "\n**Assumed, not inferred.** Nothing here classified this section's exit, so \
             callers fall back to the language's rule that a callee leaves the tracked \
             widths alone.\n",
        );
    }
    out
}

fn describe_exit(exit: ExitContract) -> String {
    let axis = |axis: Axis, exit: AxisExit| {
        let (name, verb) = axis_name(axis);
        match exit {
            AxisExit::Fixed(width) => format!("{name} {verb} `{}`", axis.annotation(width)),
            AxisExit::Preserve => format!("{name} {verb} unchanged"),
            AxisExit::Unknown => format!("{name} {verb} not classified"),
        }
    };
    let emulation = match exit.e {
        EmulationExit::Preserve => "the emulation flag is unchanged",
        EmulationExit::Fixed(EmulationState::Native) => "the machine is native",
        EmulationExit::Fixed(EmulationState::Emulation) => "the machine is in emulation mode",
        EmulationExit::Fixed(EmulationState::Unknown) | EmulationExit::Unknown => {
            "the emulation flag is not classified"
        }
        EmulationExit::Assumed => "the emulation flag is assumed unchanged",
    };
    format!(
        "{}, {}, and {emulation}",
        axis(Axis::Accumulator, exit.a),
        axis(Axis::Index, exit.i)
    )
}

/// How to name an axis, and the verb that agrees with it.
fn axis_name(axis: Axis) -> (&'static str, &'static str) {
    match axis {
        Axis::Accumulator => ("the accumulator", "is"),
        Axis::Index => ("the index registers", "are"),
    }
}

fn describe_flow(unit: &AnalyzedUnit, flow: &CallFlow) -> String {
    let inputs: Vec<String> = flow
        .inputs
        .iter()
        .map(|input| match input {
            FlowInput::Register(register) => register.k65().to_owned(),
            FlowInput::Alias { symbol, immediate } => {
                let name = unit.model.symbols.name(*symbol);
                if *immediate {
                    format!("#{name}")
                } else {
                    name.to_owned()
                }
            }
        })
        .collect();
    let outputs: Vec<String> = flow
        .outputs
        .iter()
        .map(|output| match output {
            FlowOutput::Register(register) => register.k65().to_owned(),
            FlowOutput::Flag(flag) => flag_letter(*flag).to_owned(),
        })
        .collect();
    if outputs.is_empty() {
        format!("({})", inputs.join(", "))
    } else {
        format!("({}) -> {}", inputs.join(", "), outputs.join(", "))
    }
}

fn flag_letter(flag: crate::ast::TestableFlag) -> &'static str {
    use crate::ast::TestableFlag;
    match flag {
        TestableFlag::Carry => "c",
        TestableFlag::Zero => "z",
        TestableFlag::Negative => "n",
        TestableFlag::Overflow => "v",
    }
}

// ---------------------------------------------------------------------------
// Fields
// ---------------------------------------------------------------------------

fn field_hover(context: &Context<'_>) -> Option<Hover> {
    let (layout, index) = context.field?;
    let field = context
        .unit
        .model
        .symbols
        .layout(layout)
        .fields
        .get(index)?;
    let span = context.name_span()?;
    let mut out = format!("`.{}` — a field\n", field.name);
    let _ = writeln!(out, "\nAt offset `+{}` in its layout.", field.offset);
    if field.count > 1 {
        let _ = writeln!(out, "\n`[{}]` — {} elements.", field.count, field.count);
    }
    Some(Hover {
        markdown: out,
        span,
    })
}

// ---------------------------------------------------------------------------
// Metadata queries
// ---------------------------------------------------------------------------

/// The number a `:sizeof` or `:offsetof` folded to, on its `:` or its keyword.
///
/// Read from what the resolver recorded, so the hover shows the operand the
/// compiler emitted; a query that did not fold recorded nothing and answers
/// nothing here.
fn metadata_hover(context: &Context<'_>) -> Option<Hover> {
    let [.., query, leaf] = context.path.as_slice() else {
        return None;
    };
    if query.kind != "metadata_query" || !matches!(leaf.kind.as_str(), ":" | "sizeof" | "offsetof")
    {
        return None;
    }
    // The keyword is the query's last child, so its span ends where the
    // query does — which is what tells it from a query nested in the base.
    let answer = context
        .unit
        .model
        .metadata
        .iter()
        .find(|(span, _)| span.file == query.span.file && span.end == query.span.end)
        .map(|(_, answer)| *answer)?;
    let markdown = match answer.query {
        MetadataQueryKind::SizeOf => format!(
            "`:sizeof` — {}\n\nThe size of one element. For a variable declared with \
             `* N`, the whole array is N times this.\n",
            bytes(answer.value)
        ),
        MetadataQueryKind::OffsetOf => format!(
            "`:offsetof` — `+{}`\n\nThe field starts {} after the start of its variable.\n",
            answer.value,
            bytes(answer.value)
        ),
    };
    Some(Hover {
        markdown,
        span: query.span,
    })
}

// ---------------------------------------------------------------------------
// Native instructions
// ---------------------------------------------------------------------------

/// The native instruction whose mnemonic the cursor sits on.
///
/// Classified by the compiler's own classifier, against the widths the model
/// tracked at this statement — because `lda #1` is two bytes under `@a8` and
/// three under `@a16`, and a hover that answered from the mnemonic alone
/// would be wrong exactly where the language is interesting.
fn instruction_hover(context: &Context<'_>) -> Option<Hover> {
    if context.node_kind() != "mnemonic" {
        return None;
    }
    let statement = context.statement?;
    let native = find_native(context, statement)?;
    let state = width_state(context, statement).map(|(before, _)| before);
    let mut resolver = Resolver::new(&context.unit.model.symbols, &context.unit.model.eval)
        .in_function(context.function)
        .with_widths(state.unwrap_or_else(ModeState::unknown));
    let classified = resolver.classify(native)?;
    let spec = classified.spec;

    let mut out = format!(
        "`{}` — {} addressing\n",
        native.mnemonic.text,
        spec.mode.name()
    );
    // At the widths the model tracked here, not the upper bound: `lda #1` is
    // two bytes under `@a8` and three under `@a16`, and the whole point of
    // the width model is that the compiler knows which.
    let known = state.unwrap_or_else(ModeState::unknown);
    let width = |axis: AxisState| match axis {
        AxisState::Known(width) => Some(width),
        _ => None,
    };
    let length = spec.encoded_length_at(width(known.a), width(known.i));
    let _ = writeln!(
        out,
        "\nEncodes to {}{}.",
        bytes(length * classified.repeat),
        if classified.repeat > 1 {
            format!(" ({length} × {})", classified.repeat)
        } else {
            String::new()
        }
    );
    if let Some(class) = spec.immediate_width() {
        let _ = writeln!(out, "\nOperand: {}.", immediate_class(class));
    }

    // The operand, where it folded to a literal. `SEP`/`REP` derive their
    // effects *from the mask*: with `None` the effect table has to answer for
    // every mask at once, so `sep #$20` reports writing nothing definite when
    // what it writes is `M`. The classifier already folded it, so throwing it
    // away here made the hover say less than the model knows.
    let immediate = match &classified.operand {
        Some(Operand::Immediate(KExpr::Number(value))) => Some(value.get()),
        _ => None,
    };
    let effects = crate::effects::instruction_effects(spec.mnemonic, spec.mode, immediate);
    let _ = writeln!(
        out,
        "\nReads {}; writes {}.",
        describe_cpu_state(effects.reads),
        describe_cpu_state(effects.writes)
    );

    if let Some(state) = state {
        let _ = writeln!(out, "\nSized against `{}`.", describe_state(state));
    }
    Some(Hover {
        markdown: out,
        span: native.mnemonic.span,
    })
}

/// `DBR, flags: M` — the registers, then the flags, in the datasheet's names.
fn describe_cpu_state(state: crate::effects::CpuState) -> String {
    use crate::effects::{FlagSet, RegisterSet};
    let registers = [
        (RegisterSet::A, "A"),
        (RegisterSet::X, "X"),
        (RegisterSet::Y, "Y"),
        (RegisterSet::S, "S"),
        (RegisterSet::D, "D"),
        (RegisterSet::DBR, "DBR"),
        (RegisterSet::PBR, "PBR"),
    ];
    let flags = [
        (FlagSet::N, "N"),
        (FlagSet::V, "V"),
        (FlagSet::M, "M"),
        (FlagSet::X, "X"),
        (FlagSet::D, "D"),
        (FlagSet::I, "I"),
        (FlagSet::Z, "Z"),
        (FlagSet::C, "C"),
        (FlagSet::E, "E"),
    ];
    let registers: Vec<&str> = registers
        .iter()
        .filter(|(bit, _)| state.registers.contains(*bit))
        .map(|(_, name)| *name)
        .collect();
    let flags: Vec<&str> = flags
        .iter()
        .filter(|(bit, _)| state.flags.contains(*bit))
        .map(|(_, name)| *name)
        .collect();
    let mut parts = registers;
    let flags = (!flags.is_empty()).then(|| format!("flags: {}", flags.join(", ")));
    parts.extend(flags.as_deref());
    if parts.is_empty() {
        "nothing".to_owned()
    } else {
        parts.join(", ")
    }
}

fn immediate_class(class: crate::isa::ImmediateWidthClass) -> &'static str {
    use crate::isa::ImmediateWidthClass;
    match class {
        ImmediateWidthClass::Fixed8 => "always one byte",
        ImmediateWidthClass::Fixed16 => "always two bytes",
        ImmediateWidthClass::MDependent => "one or two bytes, as the `M` flag selects",
        ImmediateWidthClass::XDependent => "one or two bytes, as the `X` flag selects",
    }
}

/// The `NativeInstruction` node carrying `statement`.
fn find_native<'a>(
    context: &Context<'a>,
    statement: StmtId,
) -> Option<&'a crate::ast::NativeInstruction> {
    match &context.statement_node(statement)?.kind {
        StatementKind::Native(native) => Some(native),
        _ => None,
    }
}

// ---------------------------------------------------------------------------
// Statements
// ---------------------------------------------------------------------------

/// What the width model believed on either side of a statement.
fn statement_hover(context: &Context<'_>) -> Option<Hover> {
    let statement = context.statement?;
    let (before, after) = width_state(context, statement)?;
    let span = statement_span(context, statement)?;
    let node = context.statement_node(statement)?;
    // `== goto .out` is a condition around a jump, and the model keys the
    // jump's bridges on the jump; the whole line is one statement to a reader.
    let bridges = match &node.kind {
        StatementKind::ConditionalJump(conditional) => bridges(context, conditional.jump.id),
        _ => bridges(context, statement),
    };

    if let StatementKind::WidthBlock(block) = &node.kind {
        return Some(Hover {
            markdown: width_block(context, block, before, after, bridges),
            span,
        });
    }

    let mut out = format!("Widths here: `{}`\n", describe_state(before));
    if after != before {
        let _ = writeln!(out, "\nAfter this statement: `{}`", describe_state(after));
    }
    let name = |id: SymbolId| format!("`{}`", context.unit.model.symbols.name(id));
    for bridge in bridges {
        let place = match bridge.anchor {
            BridgeAnchor::Before => "before this statement",
            BridgeAnchor::After => "after this statement",
            BridgeAnchor::TakenEdge => "where this jump lands",
        };
        let _ = writeln!(
            out,
            "\nEmits `{}` {place}: {}.",
            bridge_instruction(bridge),
            bridge.reason.describe(name)
        );
    }
    Some(Hover {
        markdown: out,
        span,
    })
}

/// A width block's facts: what it sets, the widths on either side of it, and
/// whether entering it costs an instruction.
///
/// The inside is read from the block's first statement rather than worked out
/// from the annotation, so it is what the model tracked; an empty block has no
/// statement to read it from and says only what it was written as.
fn width_block(
    context: &Context<'_>,
    block: &crate::ast::WidthBlock,
    before: ModeState,
    after: ModeState,
    bridges: &[Bridge],
) -> String {
    let written = block
        .width
        .iter()
        .map(|annotation| match annotation.kind {
            WidthAnnotationKind::A8 => "@a8",
            WidthAnnotationKind::A16 => "@a16",
            WidthAnnotationKind::I8 => "@i8",
            WidthAnnotationKind::I16 => "@i16",
        })
        .collect::<Vec<_>>()
        .join(" ");
    let mut out = format!("`{written}` block\n");
    let inside = block
        .body
        .statements
        .first()
        .and_then(|first| width_state(context, first.id))
        .map(|(inside, _)| inside);
    if let Some(inside) = inside {
        let _ = writeln!(out, "\nInside: `{}`", describe_state(inside));
    }
    if after == before {
        let _ = writeln!(out, "\nBefore and after: `{}`", describe_state(before));
    } else {
        let _ = writeln!(out, "\nBefore: `{}`", describe_state(before));
        let _ = writeln!(out, "\nAfter: `{}`", describe_state(after));
    }
    for bridge in bridges {
        let _ = writeln!(
            out,
            "\n{} it emits `{}`.",
            match bridge.anchor {
                BridgeAnchor::Before => "Entering",
                _ => "Leaving",
            },
            bridge_instruction(bridge)
        );
    }
    if bridges.is_empty() {
        out.push_str("\nThe widths are already set, so it emits no `REP` or `SEP`.\n");
    }
    out
}

/// `SEP #$20`, `REP #$10`.
fn bridge_instruction(bridge: &Bridge) -> String {
    let mnemonic = if bridge.width == RegisterWidth::W8 {
        "SEP"
    } else {
        "REP"
    };
    format!("{mnemonic} #${:02X}", bridge.mask)
}

fn width_state(context: &Context<'_>, statement: StmtId) -> Option<(ModeState, ModeState)> {
    let analysis = analysis_for(context)?;
    Some((analysis.before(statement)?, analysis.after(statement)?))
}

fn bridges<'a>(context: &Context<'a>, statement: StmtId) -> &'a [Bridge] {
    analysis_for(context).map_or(&[], |analysis| analysis.bridges(statement))
}

/// The width analysis covering the position: the enclosing function's, or the
/// one belonging to whichever `code { }` subblock this statement sits in.
fn analysis_for<'a>(context: &Context<'a>) -> Option<&'a crate::width::WidthAnalysis> {
    if let Some(function) = context.function {
        return context.unit.model.widths.get(&function);
    }
    // A `code { }` subblock of a top-level data block has no symbol; its
    // analysis is keyed by position, and only one of them can hold a given
    // statement.
    let statement = context.statement?;
    context
        .unit
        .model
        .data_code
        .values()
        .find(|analysis| analysis.before(statement).is_some())
}

fn statement_span(context: &Context<'_>, statement: StmtId) -> Option<Span> {
    context
        .statement_node(statement)
        .map(|statement| statement.span)
}

/// A width state in the spelling the language uses.
pub fn describe_state(state: ModeState) -> String {
    let axis = |axis: Axis, state: AxisState| match state {
        AxisState::Known(width) => axis.annotation(width).to_owned(),
        AxisState::Unknown => format!(
            "{} unknown",
            axis.annotation(RegisterWidth::W8).trim_end_matches('8')
        ),
        AxisState::Bottom => format!(
            "{} unreached",
            axis.annotation(RegisterWidth::W8).trim_end_matches('8')
        ),
    };
    let mode = match state.e {
        EmulationState::Native => "",
        EmulationState::Emulation => ", emulation mode",
        EmulationState::Unknown => ", emulation flag unknown",
    };
    format!(
        "{} {}{mode}",
        axis(Axis::Accumulator, state.a),
        axis(Axis::Index, state.i)
    )
}

/// The environment a build states, in the `--entry` spelling.
fn describe_environment(state: ModeState) -> String {
    let mode = match state.e {
        EmulationState::Emulation => "emulation",
        _ => "native",
    };
    let width = |state: AxisState, wide: &'static str, narrow: &'static str| match state {
        AxisState::Known(RegisterWidth::W16) => wide,
        _ => narrow,
    };
    format!(
        "{mode},{},{}",
        width(state.a, "a16", "a8"),
        width(state.i, "i16", "i8")
    )
}
