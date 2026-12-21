use anyhow::{Result, bail};
use std::fmt::Write as _;
use std::io::Write;
use termcolor::{Color, ColorSpec, WriteColor};
use wasmparser::*;

/// Debugging utility to dump information about a wasm binary.
///
/// This can be useful to figure out precisely how each byte of a wasm binary is
/// classified or where particular constructs are at particular offsets.
#[derive(clap::Parser)]
pub struct Opts {
    #[clap(flatten)]
    io: wasm_tools::InputOutput,
}

impl Opts {
    pub fn general_opts(&self) -> &wasm_tools::GeneralOpts {
        self.io.general_opts()
    }

    pub fn run(&self) -> Result<()> {
        let input = self.io.get_input_wasm(None)?;
        let output = self.io.output_writer()?;
        let mut d = Dump::new(&input, output);
        d.run()?;
        Ok(())
    }
}

struct Dump<'a> {
    bytes: &'a [u8],
    cur: u64,
    state: String,
    dst: Box<dyn WriteColor + 'a>,
    nesting: u32,
    offset_width: usize,
}

#[derive(Default)]
struct Indices {
    // Core module indexes
    core_types: u32,
    core_funcs: u32,
    core_globals: u32,
    core_tables: u32,
    core_memories: u32,
    core_tags: u32,
    core_modules: u32,
    core_instances: u32,
    rec_groups: u32,

    // Component indexes
    types: u32,
    funcs: u32,
    components: u32,
    instances: u32,
    values: u32,
}

enum ComponentTypeKind {
    Func,
    Component,
    Instance,
    DefinedType,
    Resource,
}

const NBYTES: usize = 4;

impl<'a> Dump<'a> {
    fn new(bytes: &'a [u8], dst: impl WriteColor + 'a) -> Dump<'a> {
        Dump {
            bytes,
            cur: 0,
            nesting: 0,
            state: String::new(),
            dst: Box::new(dst) as _,
            offset_width: format!("{:x}", bytes.len()).len() + 1,
        }
    }

    fn run(&mut self) -> Result<()> {
        self.print_module()?;
        assert_eq!(self.cur as usize, self.bytes.len());
        Ok(())
    }

    fn print_module(&mut self) -> Result<()> {
        let mut stack = Vec::new();
        let mut i = Indices::default();
        let mut component_types = Vec::new();
        self.nesting += 1;

        for item in Parser::new(0).parse_all(self.bytes) {
            match item? {
                Payload::Version {
                    num,
                    encoding,
                    range,
                } => {
                    write!(self.state, "version {num} ({encoding:?})")?;
                    self.color_print(range.end)?;
                }
                Payload::TypeSection(s) => self.section(s, "type", |me, end, rec_group| {
                    let rec_group_index = inc(&mut i.rec_groups);
                    let explicit = rec_group.is_explicit_rec_group();
                    let kind = if explicit { "explicit" } else { "implicit" };
                    writeln!(me.dst, "--- rec group {rec_group_index} ({kind}) ---")?;
                    for (offset, ty) in rec_group.into_types_and_offsets() {
                        if explicit {
                            me.print(offset)?;
                        }
                        write!(me.state, "[type {}] {ty}", inc(&mut i.core_types))?;
                    }
                    me.print(end)
                })?,
                Payload::ImportSection(s) => self.section(s, "import", |me, end, imports| {
                    let mut print_ty = |me: &mut Dump, ty: TypeRef| -> std::fmt::Result {
                        match ty {
                            TypeRef::Func(_) => {
                                write!(me.state, "[func {}]", inc(&mut i.core_funcs))?
                            }
                            TypeRef::FuncExact(_) => {
                                write!(me.state, "[func_exact {}]", inc(&mut i.core_funcs))?
                            }
                            TypeRef::Memory(_) => {
                                write!(me.state, "[memory {}]", inc(&mut i.core_memories))?
                            }
                            TypeRef::Tag(_) => write!(me.state, "[tag {}]", inc(&mut i.core_tags))?,
                            TypeRef::Table(_) => {
                                write!(me.state, "[table {}]", inc(&mut i.core_tables))?
                            }
                            TypeRef::Global(_) => {
                                write!(me.state, "[global {}]", inc(&mut i.core_globals))?
                            }
                        }
                        Ok(())
                    };

                    match imports {
                        Imports::Single(_, imp) => {
                            write!(me.state, "import ")?;
                            print_ty(me, imp.ty)?;
                            write!(me.state, " {imp:?}")?;
                        }
                        Imports::Compact1 { module, items } => {
                            writeln!(me.dst, "--- import group (common module) ---")?;
                            write!(me.state, "module: {0:?}, count: {1}", module, items.count())?;
                            for item in items.into_iter_with_offsets() {
                                let (offset, imp) = item?;
                                me.print(offset)?;
                                write!(me.state, "import ")?;
                                print_ty(me, imp.ty)?;
                                write!(me.state, " {imp:?}")?;
                            }
                        }
                        Imports::Compact2 { module, ty, names } => {
                            writeln!(me.dst, "--- import group (common module and type) ---")?;
                            write!(
                                me.state,
                                "module: {0:?}, type: {1:?}, count: {2}",
                                module,
                                ty,
                                names.count()
                            )?;
                            for item in names.into_iter_with_offsets() {
                                let (offset, imp) = item?;
                                me.print(offset)?;
                                write!(me.state, "import ")?;
                                print_ty(me, ty)?;
                                write!(me.state, " {imp:?}")?;
                            }
                        }
                    }
                    me.print(end)
                })?,
                Payload::FunctionSection(s) => {
                    let mut cnt = i.core_funcs;
                    self.section(s, "func", |me, end, f| {
                        write!(me.state, "[func {}] type {:?}", inc(&mut cnt), f)?;
                        me.print(end)
                    })?
                }
                Payload::TableSection(s) => self.section(s, "table", |me, end, t| {
                    write!(me.state, "[table {}] {:?}", inc(&mut i.core_tables), t)?;
                    me.print(end)
                })?,
                Payload::MemorySection(s) => self.section(s, "memory", |me, end, m| {
                    write!(me.state, "[memory {}] {:?}", inc(&mut i.core_memories), m)?;
                    me.print(end)
                })?,
                Payload::TagSection(s) => self.section(s, "tag", |me, end, m| {
                    write!(me.state, "[tag {}] {:?}", inc(&mut i.core_tags), m)?;
                    me.print(end)
                })?,
                Payload::ExportSection(s) => self.section(s, "export", |me, end, e| {
                    write!(me.state, "export {e:?}")?;
                    me.print(end)
                })?,
                Payload::GlobalSection(s) => self.section(s, "global", |me, _end, g| {
                    write!(me.state, "[global {}] {:?}", inc(&mut i.core_globals), g.ty)?;
                    me.print(g.init_expr.get_binary_reader().original_position())?;
                    me.print_ops(g.init_expr.get_operators_reader())
                })?,
                Payload::StartSection { func, range } => {
                    write!(self.state, "start section")?;
                    self.color_print(range.start)?;
                    write!(self.state, "start function {func}")?;
                    self.print(range.end)?;
                }
                Payload::DataCountSection { count, range } => {
                    write!(self.state, "data count section")?;
                    self.color_print(range.start)?;
                    write!(self.state, "data count {count}")?;
                    self.print(range.end)?;
                }
                Payload::ElementSection(s) => self.section(s, "element", |me, _end, i| {
                    write!(me.state, "element")?;
                    let item_count = match &i.items {
                        ElementItems::Functions(reader) => reader.count(),
                        ElementItems::Expressions(_, reader) => reader.count(),
                    };
                    match i.kind {
                        ElementKind::Passive => {
                            write!(me.state, " passive, {item_count} items")?;
                        }
                        ElementKind::Active {
                            table_index,
                            offset_expr,
                        } => {
                            write!(me.state, " table[{table_index:?}]")?;
                            me.print(offset_expr.get_binary_reader().original_position())?;
                            me.print_ops(offset_expr.get_operators_reader())?;
                            write!(me.state, "{item_count} items")?;
                        }
                        ElementKind::Declared => {
                            write!(me.state, " declared {item_count} items")?;
                        }
                    }
                    match i.items {
                        ElementItems::Functions(reader) => {
                            write!(me.state, " [indices]")?;
                            let mut iter = reader.into_iter();
                            me.print(iter.original_position())?;
                            while let Some(item) = iter.next() {
                                write!(me.state, "item {:?}", item?)?;
                                me.print(iter.original_position())?;
                            }
                        }
                        ElementItems::Expressions(ty, reader) => {
                            write!(me.state, " [exprs {ty:?}]")?;
                            let mut iter = reader.into_iter();
                            me.print(iter.original_position())?;
                            while let Some(item) = iter.next() {
                                write!(me.state, "item {:?}", item?)?;
                                me.print(iter.original_position())?;
                            }
                        }
                    }
                    Ok(())
                })?,

                Payload::DataSection(s) => self.section(s, "data", |me, end, i| {
                    match i.kind {
                        DataKind::Passive => {
                            write!(me.state, "data passive")?;
                            me.print(end - i.data.len() as u64)?;
                        }
                        DataKind::Active {
                            memory_index,
                            offset_expr,
                        } => {
                            write!(me.state, "data memory[{memory_index}]")?;
                            me.print(offset_expr.get_binary_reader().original_position())?;
                            me.print_ops(offset_expr.get_operators_reader())?;
                        }
                    }
                    me.print_byte_header()?;
                    for _ in 0..NBYTES {
                        write!(me.dst, "---")?;
                    }
                    writeln!(me.dst, "-| ... {} bytes of data", i.data.len())?;
                    me.cur = end;
                    Ok(())
                })?,

                Payload::CodeSectionStart {
                    count,
                    unchecked_range,
                    size,
                } => {
                    write!(self.state, "code section")?;
                    self.color_print(unchecked_range.start)?;
                    write!(self.state, "{count} count")?;
                    self.print(unchecked_range.end - size as u64)?;
                }

                Payload::CodeSectionEntry(body) => {
                    writeln!(
                        self.dst,
                        "============== func {} ====================",
                        inc(&mut i.core_funcs),
                    )?;
                    write!(self.state, "size of function")?;
                    self.print(body.get_binary_reader().original_position())?;
                    let mut locals = body.get_locals_reader()?;
                    write!(self.state, "{} local blocks", locals.get_count())?;
                    self.print(locals.original_position())?;
                    for _ in 0..locals.get_count() {
                        let (amt, ty) = locals.read()?;
                        write!(self.state, "{amt} locals of type {ty:?}")?;
                        self.print(locals.original_position())?;
                    }
                    self.print_ops(OperatorsReader::new(locals.get_binary_reader()))?;
                }

                // Component sections
                Payload::ModuleSection {
                    unchecked_range: range,
                    ..
                } => {
                    write!(
                        self.state,
                        "[core module {}] inline size",
                        inc(&mut i.core_modules)
                    )?;
                    self.print(range.start)?;
                    self.nesting += 1;
                    stack.push(i);
                    i = Indices::default();
                }

                Payload::InstanceSection(s) => self.section(s, "core instance", |me, end, e| {
                    write!(
                        me.state,
                        "[core instance {}] {:?}",
                        inc(&mut i.core_instances),
                        e
                    )?;
                    me.print(end)
                })?,

                Payload::CoreTypeSection(s) => self.section(s, "core type", |me, end, t| {
                    write!(me.state, "[core type {}] {:?}", inc(&mut i.core_types), t)?;
                    me.print(end)
                })?,

                Payload::ComponentSection {
                    unchecked_range: range,
                    ..
                } => {
                    write!(
                        self.state,
                        "[component {}] inline size",
                        inc(&mut i.components)
                    )?;
                    self.print(range.start)?;
                    self.nesting += 1;
                    stack.push(i);
                    i = Indices::default();
                }

                Payload::ComponentInstanceSection(s) => {
                    self.section(s, "component instance", |me, end, e| {
                        write!(me.state, "[instance {}] {:?}", inc(&mut i.instances), e)?;
                        me.print(end)
                    })?
                }

                Payload::ComponentAliasSection(s) => {
                    self.section(s, "component alias", |me, end, a| {
                        let (kind, num) = match a {
                            ComponentAlias::InstanceExport {
                                kind: ComponentExternalKind::Module,
                                ..
                            }
                            | ComponentAlias::Outer {
                                kind: ComponentOuterAliasKind::CoreModule,
                                ..
                            } => ("module", inc(&mut i.core_modules)),
                            ComponentAlias::Outer {
                                kind: ComponentOuterAliasKind::CoreType,
                                ..
                            } => ("core type", inc(&mut i.core_types)),
                            ComponentAlias::InstanceExport {
                                kind: ComponentExternalKind::Func,
                                ..
                            } => ("func", inc(&mut i.funcs)),
                            ComponentAlias::InstanceExport {
                                kind: ComponentExternalKind::Value,
                                ..
                            } => ("value", inc(&mut i.values)),
                            ComponentAlias::InstanceExport {
                                kind: ComponentExternalKind::Type,
                                ..
                            }
                            | ComponentAlias::Outer {
                                kind: ComponentOuterAliasKind::Type,
                                ..
                            } => ("type", inc(&mut i.types)),
                            ComponentAlias::InstanceExport {
                                kind: ComponentExternalKind::Instance,
                                ..
                            } => ("instance", inc(&mut i.instances)),
                            ComponentAlias::InstanceExport {
                                kind: ComponentExternalKind::Component,
                                ..
                            }
                            | ComponentAlias::Outer {
                                kind: ComponentOuterAliasKind::Component,
                                ..
                            } => ("component", inc(&mut i.components)),
                            ComponentAlias::CoreInstanceExport { kind, .. } => match kind {
                                ExternalKind::Func | ExternalKind::FuncExact => {
                                    ("core func", inc(&mut i.core_funcs))
                                }
                                ExternalKind::Table => ("core table", inc(&mut i.core_tables)),
                                ExternalKind::Memory => ("core memory", inc(&mut i.core_memories)),
                                ExternalKind::Global => ("core global", inc(&mut i.core_globals)),
                                ExternalKind::Tag => ("core tag", inc(&mut i.core_tags)),
                            },
                        };

                        write!(me.state, "alias [{kind} {num}] {a:?}")?;
                        me.print(end)
                    })?
                }

                Payload::ComponentTypeSection(s) => {
                    self.section(s, "component type", |me, end, t| {
                        write!(me.state, "[type {}] {:?}", inc(&mut i.types), t)?;
                        component_types.push(match t {
                            ComponentType::Defined(_) => ComponentTypeKind::DefinedType,
                            ComponentType::Func(_) => ComponentTypeKind::Func,
                            ComponentType::Component(_) => ComponentTypeKind::Component,
                            ComponentType::Instance(_) => ComponentTypeKind::Instance,
                            ComponentType::Resource { .. } => ComponentTypeKind::Resource,
                        });
                        me.print(end)
                    })?
                }

                Payload::ComponentImportSection(s) => {
                    self.section(s, "component import", |me, end, item| {
                        let (desc, idx) = match item.ty {
                            ComponentTypeRef::Module(..) => ("module", inc(&mut i.core_modules)),
                            ComponentTypeRef::Func(..) => ("func", inc(&mut i.funcs)),
                            ComponentTypeRef::Value(..) => ("value", inc(&mut i.values)),
                            ComponentTypeRef::Type(..) => ("type", inc(&mut i.types)),
                            ComponentTypeRef::Instance(..) => ("instance", inc(&mut i.instances)),
                            ComponentTypeRef::Component(..) => {
                                ("component", inc(&mut i.components))
                            }
                        };
                        write!(me.state, "[{desc} {idx}] {item:?}")?;
                        me.print(end)
                    })?
                }

                Payload::ComponentCanonicalSection(s) => {
                    self.section(s, "canonical function", |me, end, f| {
                        let (name, col) = match &f {
                            CanonicalFunction::Lift { .. } => ("func", &mut i.funcs),
                            CanonicalFunction::Lower { .. }
                            | CanonicalFunction::ResourceNew { .. }
                            | CanonicalFunction::ResourceDrop { .. }
                            | CanonicalFunction::ResourceRep { .. }
                            | CanonicalFunction::ThreadSpawnRef { .. }
                            | CanonicalFunction::ThreadSpawnIndirect { .. }
                            | CanonicalFunction::ThreadAvailableParallelism { .. }
                            | CanonicalFunction::ArrayNewArray { .. }
                            | CanonicalFunction::ArrayNewMemory { .. }
                            | CanonicalFunction::ArrayNewTable { .. }
                            | CanonicalFunction::BackpressureInc
                            | CanonicalFunction::BackpressureDec
                            | CanonicalFunction::TaskReturn { .. }
                            | CanonicalFunction::TaskCancel
                            | CanonicalFunction::ContextGet { .. }
                            | CanonicalFunction::ContextSet { .. }
                            | CanonicalFunction::WaitableSetNew
                            | CanonicalFunction::WaitableSetWait { .. }
                            | CanonicalFunction::WaitableSetPoll { .. }
                            | CanonicalFunction::WaitableSetDrop
                            | CanonicalFunction::WaitableJoin
                            | CanonicalFunction::SubtaskDrop
                            | CanonicalFunction::SubtaskCancel { .. }
                            | CanonicalFunction::StreamNew { .. }
                            | CanonicalFunction::StreamRead { .. }
                            | CanonicalFunction::StreamWrite { .. }
                            | CanonicalFunction::StreamForward { .. }
                            | CanonicalFunction::StreamCancelRead { .. }
                            | CanonicalFunction::StreamCancelWrite { .. }
                            | CanonicalFunction::StreamDropReadable { .. }
                            | CanonicalFunction::StreamDropWritable { .. }
                            | CanonicalFunction::FutureNew { .. }
                            | CanonicalFunction::FutureRead { .. }
                            | CanonicalFunction::FutureWrite { .. }
                            | CanonicalFunction::FutureForward { .. }
                            | CanonicalFunction::FutureCancelRead { .. }
                            | CanonicalFunction::FutureCancelWrite { .. }
                            | CanonicalFunction::FutureDropReadable { .. }
                            | CanonicalFunction::FutureDropWritable { .. }
                            | CanonicalFunction::ErrorContextNew { .. }
                            | CanonicalFunction::ErrorContextDebugMessage { .. }
                            | CanonicalFunction::ErrorContextDrop
                            | CanonicalFunction::ThreadIndex
                            | CanonicalFunction::ThreadNewIndirect { .. }
                            | CanonicalFunction::ThreadResumeLater { .. }
                            | CanonicalFunction::ThreadSuspend { .. }
                            | CanonicalFunction::ThreadYield { .. }
                            | CanonicalFunction::ThreadSuspendThenResume { .. }
                            | CanonicalFunction::ThreadYieldThenResume { .. }
                            | CanonicalFunction::ThreadSuspendThenPromote { .. }
                            | CanonicalFunction::ThreadYieldThenPromote { .. } => {
                                ("core func", &mut i.core_funcs)
                            }
                        };

                        write!(me.state, "[{} {}] {:?}", name, inc(col), f)?;
                        me.print(end)
                    })?
                }

                Payload::ComponentExportSection(s) => {
                    self.section(s, "component export", |me, end, e| {
                        write!(me.state, "export {e:?}")?;
                        me.print(end)
                    })?
                }

                Payload::ComponentStartSection { start, range } => {
                    write!(self.state, "start section")?;
                    self.print(range.start)?;
                    write!(self.state, "{start:?}")?;
                    self.print(range.end)?;
                }

                Payload::CustomSection(c) => {
                    write!(self.state, "custom section")?;
                    self.color_print(c.range().start)?;
                    write!(self.state, "name: {:?}", c.name())?;
                    self.print(c.data_offset())?;
                    match c.as_known() {
                        KnownCustom::Name(iter) => {
                            self.print_subsections(iter.sections, |me, item, pos| {
                                me.print_core_name(item, pos)
                            })?;
                        }
                        KnownCustom::ComponentName(iter) => {
                            self.print_subsections(iter, |me, item, pos| {
                                me.print_component_name(item, pos)
                            })?;
                        }
                        KnownCustom::Producers(iter) => {
                            self.print_iter(iter, |me, _pos, item| {
                                write!(me.state, "field: {}", item.name)?;
                                me.print(item.values.range().start)?;

                                me.print_iter(item.values, |me, pos, item| {
                                    write!(me.state, "{item:?}")?;
                                    me.print(pos)
                                })
                            })?;
                        }
                        KnownCustom::Dylink0(iter) => {
                            self.print_subsections(iter, |me, item, pos| {
                                write!(me.state, "{item:?}")?;
                                me.print(pos)
                            })?;
                        }
                        KnownCustom::BranchHints(iter) => {
                            self.print_iter(iter, |me, _pos, item| {
                                write!(me.state, "func: {}", item.func)?;
                                me.print(item.hints.range().start)?;

                                me.print_iter(item.hints, |me, pos, item| {
                                    write!(me.state, "{item:?}")?;
                                    me.print(pos)
                                })
                            })?;
                        }
                        KnownCustom::CoreDump(s) => {
                            write!(self.state, "name: {}", s.name)?;
                            self.print(c.range().end)?;
                        }
                        KnownCustom::CoreDumpModules(s) => {
                            write!(self.state, "modules: {:?}", s.modules)?;
                            self.print(c.range().end)?;
                        }
                        KnownCustom::CoreDumpInstances(s) => {
                            write!(self.state, "instances: {:?}", s.instances)?;
                            self.print(c.range().end)?;
                        }
                        KnownCustom::CoreDumpStack(s) => {
                            write!(self.state, "stacks: {} / {:?}", s.name, s.frames)?;
                            self.print(c.range().end)?;
                        }
                        KnownCustom::Linking(s) => {
                            let subsections = s.subsections();
                            write!(self.state, "linking version {}", s.version())?;
                            self.print(subsections.range().start)?;
                            self.print_subsections(subsections, |me, item, pos| {
                                me.print_linking_subsection(item, pos)
                            })?;
                        }
                        KnownCustom::Reloc(s) => {
                            let entries = s.entries();
                            write!(self.state, "section {}", s.section_index())?;
                            self.print(entries.range().start)?;
                            self.print_iter(entries, |me, pos, item| {
                                write!(me.state, "{item:?}")?;
                                me.print(pos)
                            })?;
                        }
                        _other => {
                            self.print_byte_header()?;
                            for _ in 0..NBYTES {
                                write!(self.dst, "---")?;
                            }
                            writeln!(self.dst, "-| ... {} bytes of data", c.data().len())?;
                            self.cur = c.range().end;
                        }
                    }
                }
                Payload::End(_) => {
                    self.nesting -= 1;
                    if self.nesting > 0 {
                        i = stack.pop().unwrap();
                    }
                }
                other => match other.as_section() {
                    Some((id, range)) => {
                        write!(self.state, "unknown section: {id}")?;
                        self.color_print(range.start)?;
                        self.print_byte_header()?;
                        for _ in 0..NBYTES {
                            write!(self.dst, "---")?;
                        }
                        let len = (range.start as usize..range.end as usize).len();
                        writeln!(self.dst, "-| ... {len} bytes of data")?;
                        self.cur = range.end;
                    }
                    None => {
                        bail!("unsupported payload {other:?}")
                    }
                },
            }
        }

        Ok(())
    }

    fn print_name_map(&mut self, thing: &str, n: NameMap<'_>) -> Result<()> {
        self.section(
            n.names.into(),
            &format!("{thing} name"),
            |me, end, naming| {
                write!(me.state, "{naming:?}")?;
                me.print(end)
            },
        )
    }

    fn print_indirect_name_map(
        &mut self,
        thing_a: &str,
        thing_b: &str,
        n: IndirectNameMap<'_>,
    ) -> Result<()> {
        self.section(n.names.into(), thing_b, |me, _end, naming| {
            write!(me.state, "{} {} ", thing_a, naming.index)?;
            me.print_name_map(thing_b, naming.names)
        })
    }

    fn print_subsections<'b, T>(
        &mut self,
        mut section: Subsections<'b, T>,
        print_item: impl Fn(&mut Self, T, u64) -> Result<()>,
    ) -> Result<()>
    where
        T: wasmparser::Subsection<'b>,
    {
        while let Some(item) = section.next() {
            let pos = section.original_position();

            let err = match item {
                Ok(item) => match print_item(self, item, pos) {
                    Ok(()) => continue,
                    Err(e) => e.downcast()?,
                },
                Err(e) => e,
            };
            if self.cur != pos {
                if self.state.is_empty() {
                    write!(self.state, "???")?;
                }
                self.print(pos)?;
            }
            self.print_byte_header()?;
            for _ in 0..NBYTES {
                write!(self.dst, "---")?;
            }
            let remaining = section.range().end - pos;
            writeln!(
                self.dst,
                "-| ... failed to decode {remaining} more bytes: {err}"
            )?;
            self.cur += remaining;
            break;
        }
        Ok(())
    }

    fn print_core_name(&mut self, name: Name<'_>, end: u64) -> Result<()> {
        match name {
            Name::Module { name, name_range } => {
                write!(self.state, "module name")?;
                self.print(name_range.start)?;
                write!(self.state, "{name:?}")?;
                self.print(name_range.end)?;
            }
            Name::Function(n) => self.print_name_map("function", n)?,
            Name::Local(n) => self.print_indirect_name_map("function", "local", n)?,
            Name::Label(n) => self.print_indirect_name_map("function", "label", n)?,
            Name::Type(n) => self.print_name_map("type", n)?,
            Name::Table(n) => self.print_name_map("table", n)?,
            Name::Memory(n) => self.print_name_map("memory", n)?,
            Name::Global(n) => self.print_name_map("global", n)?,
            Name::Element(n) => self.print_name_map("element", n)?,
            Name::Data(n) => self.print_name_map("data", n)?,
            Name::Field(n) => self.print_indirect_name_map("type", "field", n)?,
            Name::Tag(n) => self.print_name_map("tag", n)?,
            Name::Parameter(n) => self.print_indirect_name_map("func", "param", n)?,
            Name::TagParameter(n) => self.print_indirect_name_map("tag", "param", n)?,
            Name::Unknown { ty, range, .. } => {
                write!(self.state, "unknown names: {ty}")?;
                self.print(range.start)?;
                self.print(end)?;
            }
        }
        Ok(())
    }

    fn print_component_name(&mut self, name: ComponentName<'_>, end: u64) -> Result<()> {
        match name {
            ComponentName::Component { name, name_range } => {
                write!(self.state, "component name")?;
                self.print(name_range.start)?;
                write!(self.state, "{name:?}")?;
                self.print(name_range.end)?;
            }
            ComponentName::CoreFuncs(n) => self.print_name_map("core func", n)?,
            ComponentName::CoreTables(n) => self.print_name_map("core table", n)?,
            ComponentName::CoreGlobals(n) => self.print_name_map("core global", n)?,
            ComponentName::CoreMemories(n) => self.print_name_map("core memory", n)?,
            ComponentName::CoreTags(n) => self.print_name_map("core tag", n)?,
            ComponentName::CoreInstances(n) => self.print_name_map("core instance", n)?,
            ComponentName::CoreModules(n) => self.print_name_map("core module", n)?,
            ComponentName::CoreTypes(n) => self.print_name_map("core type", n)?,
            ComponentName::Types(n) => self.print_name_map("type", n)?,
            ComponentName::Instances(n) => self.print_name_map("instance", n)?,
            ComponentName::Components(n) => self.print_name_map("component", n)?,
            ComponentName::Funcs(n) => self.print_name_map("func", n)?,
            ComponentName::Values(n) => self.print_name_map("value", n)?,
            ComponentName::Unknown { ty, range, .. } => {
                write!(self.state, "unknown names: {ty}")?;
                self.print(range.start)?;
                self.print(end)?;
            }
        }
        Ok(())
    }

    fn print_linking_subsection(&mut self, s: Linking<'_>, end: u64) -> Result<()> {
        match s {
            Linking::SegmentInfo(map) => self.section(map, "segment info", |me, pos, item| {
                write!(me.state, "{item:?}")?;
                me.print(pos)
            }),
            Linking::InitFuncs(map) => self.section(map, "init funcs", |me, pos, item| {
                write!(me.state, "{item:?}")?;
                me.print(pos)
            }),
            Linking::ComdatInfo(map) => self.section(map, "comdat info", |me, pos, item| {
                write!(me.state, "{item:?}")?;
                me.print(pos)
            }),
            Linking::SymbolTable(map) => self.section(map, "symbol table", |me, pos, item| {
                write!(me.state, "{item:?}")?;
                me.print(pos)
            }),
            Linking::TargetArch(arch) => {
                write!(self.state, "target arch: {arch:?}")?;
                self.print(end)
            }
            Linking::Unknown { ty, range, .. } => {
                write!(self.state, "unknown subsection: {ty}")?;
                self.print(range.start)?;
                self.print(end)
            }
        }
    }

    fn section<'b, T>(
        &mut self,
        iter: SectionLimited<'b, T>,
        name: &str,
        print: impl FnMut(&mut Self, u64, T) -> Result<()>,
    ) -> Result<()>
    where
        T: FromReader<'b>,
    {
        write!(self.state, "{name} section")?;
        self.color_print(iter.range().start)?;
        self.print_iter(iter, print)
    }

    fn print_iter<'b, T>(
        &mut self,
        iter: SectionLimited<'b, T>,
        mut print: impl FnMut(&mut Self, u64, T) -> Result<()>,
    ) -> Result<()>
    where
        T: FromReader<'b>,
    {
        write!(self.state, "{} count", iter.count())?;
        let mut iter = iter.into_iter();
        self.print(iter.original_position())?;
        while let Some(item) = iter.next() {
            print(self, iter.original_position(), item?)?;
        }
        Ok(())
    }

    fn print_ops(&mut self, mut i: OperatorsReader) -> Result<()> {
        while !i.eof() {
            match i.visit_operator(self) {
                Ok(()) => {}
                Err(_) => write!(self.state, "??")?,
            }
            self.print(i.original_position())?;
        }
        Ok(())
    }

    fn color_print(&mut self, end: u64) -> Result<()> {
        self.print_(end, true)
    }

    fn print(&mut self, end: u64) -> Result<()> {
        self.print_(end, false)
    }

    fn print_(&mut self, end: u64, color: bool) -> Result<()> {
        assert!(
            self.cur < end,
            "{:#x} >= {:#x}\ntrying to print: {}",
            self.cur,
            end,
            self.state,
        );
        let range = self.cur as usize..end as usize;
        let bytes = &self.bytes[range];
        self.print_byte_header()?;
        for (i, chunk) in bytes.chunks(NBYTES).enumerate() {
            if i > 0 {
                for _ in 0..self.nesting - 1 {
                    write!(self.dst, "  ")?;
                }
                for _ in 0..self.offset_width {
                    write!(self.dst, " ")?;
                }
                write!(self.dst, "   |")?;
            }
            for j in 0..NBYTES {
                match chunk.get(j) {
                    Some(b) => write!(self.dst, " {b:02x}")?,
                    None => write!(self.dst, "   ")?,
                }
            }
            if i == 0 {
                write!(self.dst, " | ")?;
                if color {
                    self.dst
                        .set_color(ColorSpec::new().set_fg(Some(Color::Green)))?;
                }
                write!(self.dst, "{}", &self.state)?;
                self.dst.set_color(ColorSpec::new().set_fg(None))?;
                self.state.truncate(0);
            }
            writeln!(self.dst)?;
        }
        self.cur = end;
        Ok(())
    }

    fn print_byte_header(&mut self) -> Result<()> {
        for _ in 0..self.nesting - 1 {
            write!(self.dst, "  ")?;
        }
        write!(
            self.dst,
            "{:#width$x} |",
            self.cur,
            width = self.offset_width + 2
        )?;
        Ok(())
    }
}

fn inc(spot: &mut u32) -> u32 {
    let ret = *spot;
    *spot += 1;
    ret
}

macro_rules! define_visit_operator {
    ($(@$proposal:ident $op:ident $({ $($arg:ident: $argty:ty),* })? => $visit:ident ($($ann:tt)*))*) => {
        $(
            fn $visit(&mut self $($(,$arg: $argty)*)?) {
                write!(
                    self.state,
                    concat!(
                        "{}"
                        $( $(, " ", stringify!($arg), ":{:?}")* )?
                    ),
                    stringify!($visit).strip_prefix("visit_").unwrap(),
                    $( $($arg,)* )?
                ).unwrap();
            }
        )*
    }
}

impl<'a> VisitOperator<'a> for Dump<'_> {
    type Output = ();

    fn simd_visitor(&mut self) -> Option<&mut dyn VisitSimdOperator<'a, Output = Self::Output>> {
        Some(self)
    }

    wasmparser::for_each_visit_operator!(define_visit_operator);
}

impl<'a> VisitSimdOperator<'a> for Dump<'_> {
    wasmparser::for_each_visit_simd_operator!(define_visit_operator);
}
