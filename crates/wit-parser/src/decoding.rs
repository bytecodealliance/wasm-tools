use crate::*;
use alloc::string::{String, ToString};
use alloc::vec;
use alloc::vec::Vec;
use anyhow::{Context, Result, anyhow, bail, ensure};
use core::mem;
use std::io::Read;
use wasmparser::Chunk;
use wasmparser::{
    ComponentExternalKind, Parser, Payload, PrimitiveValType, ValidPayload, Validator,
    WasmFeatures,
    component_types::{
        ComponentAnyTypeId, ComponentDefinedType, ComponentEntityType, ComponentItem,
        ComponentType, ComponentValType,
    },
    names::{
        AccessorKind as ComponentAccessorKind, ComponentName, ComponentNameKind, ResourceFuncKind,
    },
    types,
    types::Types,
};

/// Represents information about a decoded WebAssembly component.
struct ComponentInfo {
    /// Wasmparser-defined type information learned after a component is fully
    /// validated.
    types: types::Types,
    /// List of all imports and exports from this component.
    externs: Vec<(String, Extern)>,
    /// Decoded package metadata
    package_metadata: Option<PackageMetadata>,
}

enum Extern {
    Import(ComponentItem),
    Export(ComponentItem),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum WitEncodingVersion {
    V1,
    V2,
}

impl ComponentInfo {
    /// Creates a new component info by parsing the given WebAssembly component bytes.
    fn from_reader(mut reader: impl Read) -> Result<Self> {
        let mut validator = Validator::new_with_features(WasmFeatures::all());
        let mut externs = Vec::new();
        let mut depth = 1;
        let mut types = None;
        let mut _package_metadata = None;
        let mut cur = Parser::new(0);
        let mut eof = false;
        let mut stack = Vec::new();
        let mut buffer = Vec::new();

        loop {
            let chunk = cur.parse(&buffer, eof)?;
            let (payload, consumed) = match chunk {
                Chunk::NeedMoreData(hint) => {
                    ensure!(!eof, "unexpected end of input"); // otherwise an error would be returned

                    // Read up to the hint into our buffer, which grows with
                    // what is read: the hint comes from the input, so it may
                    // be far more than there is.
                    let n = (&mut reader).take(hint as u64).read_to_end(&mut buffer)?;
                    eof = n == 0;
                    continue;
                }

                Chunk::Parsed { consumed, payload } => (payload, consumed),
            };
            match validator.payload(&payload)? {
                ValidPayload::Ok => {}
                ValidPayload::Parser(_) => depth += 1,
                ValidPayload::End(t) => {
                    depth -= 1;
                    if depth == 0 {
                        types = Some(t);
                    }
                }
                ValidPayload::Func(..) => {}
            }

            match payload {
                Payload::ComponentImportSection(s) if depth == 1 => {
                    for import in s {
                        let import = import?;
                        let ty = validator
                            .types(0)
                            .and_then(|t| t.component_item_for_import(import.name.name))
                            .with_context(|| {
                                format!("no type for import `{}`", import.name.name)
                            })?;
                        externs.push((import.name.name.to_string(), Extern::Import(ty.clone())));
                    }
                }
                Payload::ComponentExportSection(s) if depth == 1 => {
                    for export in s {
                        let export = export?;
                        let ty = validator
                            .types(0)
                            .and_then(|t| t.component_item_for_export(export.name.name))
                            .with_context(|| {
                                format!("no type for export `{}`", export.name.name)
                            })?;
                        externs.push((export.name.name.to_string(), Extern::Export(ty.clone())));
                    }
                }
                #[cfg(feature = "serde")]
                Payload::CustomSection(s) if s.name() == PackageMetadata::SECTION_NAME => {
                    if _package_metadata.is_some() {
                        bail!("multiple {:?} sections", PackageMetadata::SECTION_NAME);
                    }
                    _package_metadata = Some(PackageMetadata::decode(s.data())?);
                }
                Payload::ModuleSection { parser, .. }
                | Payload::ComponentSection { parser, .. } => {
                    stack.push(cur.clone());
                    cur = parser.clone();
                }
                Payload::End(_) => {
                    if let Some(parent_parser) = stack.pop() {
                        cur = parent_parser.clone();
                    } else {
                        break;
                    }
                }
                _ => {}
            }

            // once we're done processing the payload we can forget the
            // original.
            buffer.drain(..consumed);
        }

        Ok(Self {
            types: types.context("component has no end")?,
            externs,
            package_metadata: _package_metadata,
        })
    }

    fn is_wit_package(&self) -> Option<WitEncodingVersion> {
        // all wit package exports must be types (component or defined), and
        // there must be at least one
        if self.externs.is_empty() {
            return None;
        }

        if !self.externs.iter().all(|(name, item)| match item {
            Extern::Export(export) => match export.ty {
                ComponentEntityType::Type { created, .. } => matches!(
                    created,
                    ComponentAnyTypeId::Component(_) | ComponentAnyTypeId::Defined(_)
                ),
                _ => false,
            },

            // A package's definitions are all exported, with one exception: a
            // package-scope type defined in terms of one from another package
            // has no wrapping component-type to hold the `import` naming where
            // that definition came from, so the import lands here instead.
            Extern::Import(import) => {
                matches!(import.ty, ComponentEntityType::Type { .. }) && is_qualified_name(name)
            }
        }) {
            return None;
        }

        // The distinction between v1 and v2 encoding formats is the structure of the export
        // strings for each component. The v1 format uses "<namespace>:<package>/wit" as the name
        // for the top-level exports, while the v2 format uses the unqualified name of the encoded
        // entity.
        // Package-scope type imports can precede the first export, so the
        // encoding version is read from an export rather than `externs[0]`.
        let (first_export, _) = self
            .externs
            .iter()
            .find(|(_, item)| matches!(item, Extern::Export(_)))?;
        match crate::parse_component_name(first_export).ok()?.kind() {
            ComponentNameKind::Interface(name) if name.interface().as_str() == "wit" => {
                Some(WitEncodingVersion::V1)
            }
            ComponentNameKind::Plain(name) if name.is_bare() => Some(WitEncodingVersion::V2),
            _ => None,
        }
    }

    fn decode_wit_v1_package(&self) -> Result<(Resolve, PackageId)> {
        let mut decoder = WitPackageDecoder::new(&self.types);

        let mut pkg = None;
        for (name, item) in self.externs.iter() {
            let export = match item {
                Extern::Export(e) => e,
                _ => bail!("WIT package import `{name}` is not supported"),
            };
            if pkg.is_some() {
                bail!("more than one top-level exported component type found");
            }
            let name = crate::parse_component_name(name)?;
            pkg = Some(
                decoder
                    .decode_v1_package(&name, export)
                    .with_context(|| format!("failed to decode document `{name}`"))?,
            );
        }

        let pkg = pkg.ok_or_else(|| anyhow!("no exported component type found"))?;
        let (mut resolve, package) = decoder.finish(pkg)?;
        if let Some(package_metadata) = &self.package_metadata {
            package_metadata.inject(&mut resolve, package)?;
        }
        Ok((resolve, package))
    }

    fn decode_wit_v2_package(&self) -> Result<(Resolve, PackageId)> {
        let mut decoder = WitPackageDecoder::new(&self.types);

        let mut pkg_name = None;

        let mut interfaces = IndexMap::default();
        let mut worlds = IndexMap::default();
        let mut types = IndexMap::default();
        let mut fields = PackageFields {
            interfaces: &mut interfaces,
            worlds: &mut worlds,
            types: &mut types,
        };

        for (export_name, item) in self.externs.iter() {
            let export = match item {
                Extern::Export(e) => e,

                // An import here either binds one of this package's own
                // exported types under its fully-qualified name, which is how
                // the package name of a package without interfaces or worlds
                // is recovered, or it names a package-scope type from another
                // package that this package's own definitions depend on.
                Extern::Import(import) => {
                    if let Some(owner) =
                        decoder.match_self_package_type_import(export_name, import, &fields)?
                    {
                        if let Some(prev) = pkg_name.as_ref() {
                            if *prev != owner {
                                bail!("item defined with mismatched package name")
                            }
                        } else {
                            pkg_name = Some(owner);
                        }
                        continue;
                    }
                    decoder
                        .register_package_type_import(export_name, import, None, &mut fields)
                        .with_context(|| format!("failed to process import `{export_name}`"))?;
                    continue;
                }
            };
            match export.ty {
                ComponentEntityType::Type {
                    created: ComponentAnyTypeId::Defined(_),
                    ..
                } => {
                    let name = {
                        let parsed = crate::parse_component_name(export_name)
                            .with_context(|| format!("invalid export name `{export_name}`"))?;
                        match parsed.kind() {
                            ComponentNameKind::Plain(plain) if plain.is_bare() => {
                                plain.as_str().to_string()
                            }
                            _ => bail!(
                                "package-scope type export `{export_name}` must be a kebab name"
                            ),
                        }
                    };
                    let id = decoder.register_type_export(&name, export, TypeOwner::None)?;
                    let prev = fields.types.insert(name, id);
                    if prev.is_some() {
                        bail!("duplicate package-scope type export");
                    }
                }
                ComponentEntityType::Type {
                    created: ComponentAnyTypeId::Component(id),
                    ..
                } => {
                    let component = &self.types[id];

                    // The single export of this component will determine if it's a world or an interface:
                    // worlds export a component, while interfaces export an instance.
                    if component.exports.len() != 1 {
                        bail!(
                            "Expected a single export, but found {} instead",
                            component.exports.len()
                        );
                    }

                    let name = component
                        .exports
                        .keys()
                        .nth(0)
                        .context("expected an export")?;

                    let item = &component.exports[name];
                    let name = match item.ty {
                        ComponentEntityType::Component(_) => {
                            let package_name =
                                decoder.decode_world(name.as_str(), item, &mut fields)?;
                            package_name
                        }
                        ComponentEntityType::Instance(_) => {
                            let package_name = decoder.decode_interface(
                                name.as_str(),
                                &component.imports,
                                item,
                                &mut fields,
                            )?;
                            package_name
                        }
                        _ => bail!(
                            "cannot represent this component in WIT: package export `{name}` is \
                             not an instance or component"
                        ),
                    };

                    if let Some(pkg_name) = pkg_name.as_ref() {
                        // TODO: when we have fully switched to the v2 format, we should switch to parsing
                        // multiple wit documents instead of bailing.
                        if pkg_name != &name {
                            bail!("item defined with mismatched package name")
                        }
                    } else {
                        pkg_name.replace(name);
                    }
                }
                _ => bail!("WIT package export `{export_name}` is not a component type"),
            }
        }

        let pkg = if let Some(name) = pkg_name {
            Package {
                name,
                docs: Docs::default(),
                interfaces,
                worlds,
                types,
            }
        } else if !types.is_empty() {
            // A package encoded with self-describing type imports never lands
            // here; this is only reachable for binaries produced before those
            // imports were emitted for packages without interfaces or worlds.
            bail!(
                "cannot recover the package name of this WIT package: it contains \
                 only package-scope types and no fully-qualified names; re-encode \
                 it with a newer version of wit-component"
            );
        } else {
            bail!("no exported component type found");
        };

        let (mut resolve, package) = decoder.finish(pkg)?;
        if let Some(package_metadata) = &self.package_metadata {
            package_metadata.inject(&mut resolve, package)?;
        }
        Ok((resolve, package))
    }

    fn decode_component(&self) -> Result<(Resolve, WorldId)> {
        ensure!(
            self.is_wit_package().is_none(),
            "expected a component, not a WIT package"
        );
        let mut decoder = WitPackageDecoder::new(&self.types);
        // Note that this name is arbitrarily chosen. We may one day perhaps
        // want to encode this in the component binary format itself, but for
        // now it shouldn't be an issue to have a defaulted name here.
        let world_name = "root";
        let world = decoder.resolve.worlds.alloc(World {
            name: world_name.to_string(),
            docs: Default::default(),
            imports: Default::default(),
            exports: Default::default(),
            package: None,
            includes: Default::default(),
            stability: Default::default(),
            span: Default::default(),
        });
        let mut package = Package {
            // Similar to `world_name` above this is arbitrarily chosen as it's
            // not otherwise encoded in a binary component. This theoretically
            // shouldn't cause issues, however.
            name: PackageName {
                namespace: "root".to_string(),
                version: None,
                name: "component".to_string(),
            },
            docs: Default::default(),
            worlds: [(world_name.to_string(), world)].into_iter().collect(),
            interfaces: Default::default(),
            types: Default::default(),
        };

        let mut fields = PackageFields {
            worlds: &mut package.worlds,
            interfaces: &mut package.interfaces,
            types: &mut package.types,
        };

        for (name, item) in self.externs.iter() {
            match item {
                Extern::Import(i) => {
                    decoder.decode_component_import(name, i, world, &mut fields)?
                }
                Extern::Export(e) => {
                    decoder.decode_component_export(name, e, world, &mut fields)?
                }
            }
        }

        let (mut resolve, pkg) = decoder.finish(package)?;
        if let Some(package_metadata) = &self.package_metadata {
            package_metadata.inject(&mut resolve, pkg)?;
        }
        Ok((resolve, world))
    }
}

/// Result of the [`decode`] function.
pub enum DecodedWasm {
    /// The input to [`decode`] was one or more binary-encoded WIT package(s).
    ///
    /// The full resolve graph is here plus the identifier of the packages that
    /// were encoded. Note that other packages may be within the resolve if any
    /// of the main packages refer to other, foreign packages.
    WitPackage(Resolve, PackageId),

    /// The input to [`decode`] was a component and its interface is specified
    /// by the world here.
    Component(Resolve, WorldId),
}

impl DecodedWasm {
    /// Returns the [`Resolve`] for WIT types contained.
    pub fn resolve(&self) -> &Resolve {
        match self {
            DecodedWasm::WitPackage(resolve, _) => resolve,
            DecodedWasm::Component(resolve, _) => resolve,
        }
    }

    /// Returns the main packages of what was decoded.
    pub fn package(&self) -> PackageId {
        match self {
            DecodedWasm::WitPackage(_, id) => *id,
            DecodedWasm::Component(resolve, world) => resolve.worlds[*world].package.unwrap(),
        }
    }
}

/// Decode for incremental reading
pub fn decode_reader(reader: impl Read) -> Result<DecodedWasm> {
    let info = ComponentInfo::from_reader(reader)?;

    if let Some(version) = info.is_wit_package() {
        match version {
            WitEncodingVersion::V1 => {
                log::debug!("decoding a v1 WIT package encoded as wasm");
                let (resolve, pkg) = info.decode_wit_v1_package()?;
                Ok(DecodedWasm::WitPackage(resolve, pkg))
            }
            WitEncodingVersion::V2 => {
                log::debug!("decoding a v2 WIT package encoded as wasm");
                let (resolve, pkg) = info.decode_wit_v2_package()?;
                Ok(DecodedWasm::WitPackage(resolve, pkg))
            }
        }
    } else {
        log::debug!("inferring the WIT of a concrete component");
        let (resolve, world) = info.decode_component()?;
        Ok(DecodedWasm::Component(resolve, world))
    }
}

/// Decodes an in-memory WebAssembly binary into a WIT [`Resolve`] and
/// associated metadata.
///
/// The WebAssembly binary provided here can either be a
/// WIT-package-encoded-as-binary or an actual component itself. A [`Resolve`]
/// is always created and the return value indicates which was detected.
pub fn decode(bytes: &[u8]) -> Result<DecodedWasm> {
    decode_reader(bytes)
}

/// Decodes the single component type `world` specified as a WIT world.
///
/// The `world` should be an exported component type. The `world` must have been
/// previously created via `encode_world` meaning that it is a component that
/// itself imports nothing and exports a single component, and the single
/// component export represents the world. The name of the export is also the
/// name of the package/world/etc.
pub fn decode_world(wasm: &[u8]) -> Result<(Resolve, WorldId)> {
    let mut validator = Validator::new_with_features(WasmFeatures::all());
    let mut exports = Vec::new();
    let mut depth = 1;
    let mut types = None;

    for payload in Parser::new(0).parse_all(wasm) {
        let payload = payload?;

        match validator.payload(&payload)? {
            ValidPayload::Ok => {}
            ValidPayload::Parser(_) => depth += 1,
            ValidPayload::End(t) => {
                depth -= 1;
                if depth == 0 {
                    types = Some(t);
                }
            }
            ValidPayload::Func(..) => {}
        }

        match payload {
            Payload::ComponentExportSection(s) if depth == 1 => {
                for export in s {
                    exports.push(export?);
                }
            }
            _ => {}
        }
    }

    if exports.len() != 1 {
        bail!("expected one export in component");
    }
    if exports[0].kind != ComponentExternalKind::Type {
        bail!("expected an export of a type");
    }
    if exports[0].ty.is_some() {
        bail!("expected an un-ascribed exported type");
    }
    let types = types.as_ref().context("component has no end")?;
    let world = match types.as_ref().component_any_type_at(exports[0].index) {
        ComponentAnyTypeId::Component(c) => c,
        _ => bail!("expected an exported component type"),
    };

    let mut decoder = WitPackageDecoder::new(types);
    let mut interfaces = IndexMap::default();
    let mut worlds = IndexMap::default();
    let mut pkg_types = IndexMap::default();
    let ty = &types[world];
    if ty.imports.len() != 0 || ty.exports.len() != 1 {
        bail!(
            "cannot represent this component in WIT: expected an exported component type with \
             no imports and one export"
        );
    }
    let name = ty.exports.keys().nth(0).context("expected an export")?;
    let name = decoder.decode_world(
        name,
        &ty.exports[0],
        &mut PackageFields {
            interfaces: &mut interfaces,
            worlds: &mut worlds,
            types: &mut pkg_types,
        },
    )?;
    let (resolve, pkg) = decoder.finish(Package {
        name,
        interfaces,
        worlds,
        types: pkg_types,
        docs: Default::default(),
    })?;
    // The package decoded here should only have a single world so extract that
    // here to return.
    let world = *resolve.packages[pkg]
        .worlds
        .values()
        .next()
        .context("expected a world")?;
    Ok((resolve, world))
}

struct PackageFields<'a> {
    interfaces: &'a mut IndexMap<String, InterfaceId>,
    worlds: &'a mut IndexMap<String, WorldId>,
    types: &'a mut IndexMap<String, TypeId>,
}

struct WitPackageDecoder<'a> {
    resolve: Resolve,
    types: &'a Types,
    foreign_packages: IndexMap<String, Package>,
    iface_to_package_index: HashMap<InterfaceId, usize>,
    named_interfaces: HashMap<String, InterfaceId>,

    /// A map which tracks named resources to what their corresponding `TypeId`
    /// is. This first layer of key in this map is the owner scope of a
    /// resource, more-or-less the `world` or `interface` that it's defined
    /// within. The second layer of this map is keyed by name of the resource
    /// and points to the actual ID of the resource.
    ///
    /// This map is populated in `register_type_export`.
    resources: HashMap<TypeOwner, HashMap<String, TypeId>>,

    /// A map from a type id to what it's been translated to.
    type_map: HashMap<ComponentAnyTypeId, TypeId>,
}

impl WitPackageDecoder<'_> {
    fn new<'a>(types: &'a Types) -> WitPackageDecoder<'a> {
        WitPackageDecoder {
            resolve: Resolve::default(),
            types,
            type_map: HashMap::new(),
            foreign_packages: Default::default(),
            iface_to_package_index: Default::default(),
            named_interfaces: Default::default(),
            resources: Default::default(),
        }
    }

    fn decode_v1_package(&mut self, name: &ComponentName, item: &ComponentItem) -> Result<Package> {
        let ty = match item.ty {
            ComponentEntityType::Type {
                created: ComponentAnyTypeId::Component(id),
                ..
            } => &self.types[id],
            _ => bail!("package `{name}` is not a component type"),
        };

        let mut package = Package {
            // The name encoded for packages must be of the form `foo:bar/wit`
            // where "wit" is just a placeholder for now. The package name in
            // this case would be `foo:bar`.
            name: match name.kind() {
                ComponentNameKind::Interface(name) if name.interface().as_str() == "wit" => {
                    name.to_package_name(item)?
                }
                _ => bail!("package name is not a valid id: {name}"),
            },
            docs: Default::default(),
            interfaces: Default::default(),
            worlds: Default::default(),
            types: Default::default(),
        };

        let package_name = package.name.clone();
        let mut fields = PackageFields {
            interfaces: &mut package.interfaces,
            worlds: &mut package.worlds,
            types: &mut package.types,
        };

        // Process all imports for this package first, where imports are
        // importing from remote packages.
        for (name, item) in ty.imports.iter() {
            self.register_component_type_import(name, item, &package_name, &mut fields)
                .with_context(|| format!("failed to process import `{name}`"))?;
        }

        for (name, ty) in ty.exports.iter() {
            // Everything a package exports is part of that package, so its
            // name must agree with the package's, version included.
            if let Ok(parsed) = crate::parse_component_name(name) {
                if let ComponentNameKind::Interface(iface) = parsed.kind() {
                    if iface.to_package_name(ty)? != package.name {
                        bail!(
                            "cannot represent this component in WIT: package export `{name}` \
                             is not in package `{}`",
                            package.name
                        );
                    }
                }
            }
            match ty.ty {
                ComponentEntityType::Instance(_) => {
                    let (key, _) = self
                        .register_interface(name.as_str(), ty, &mut fields)
                        .with_context(|| format!("failed to process export `{name}`"))?;
                    // An interface in a package needs a name to be part of it.
                    if let WorldKey::Name(_) = key {
                        bail!(
                            "cannot represent this component in WIT: package export `{name}` \
                             doesn't have an interface's name"
                        );
                    }
                }
                ComponentEntityType::Component(idx) => {
                    let ty = &self.types[idx];
                    self.register_world(name.as_str(), ty, &package_name, &mut fields)
                        .with_context(|| format!("failed to process export `{name}`"))?;
                }
                ComponentEntityType::Type {
                    created: ComponentAnyTypeId::Defined(_),
                    ..
                } => {
                    let id = self.register_type_export(name.as_str(), ty, TypeOwner::None)?;
                    let prev = fields.types.insert(name.to_string(), id);
                    if prev.is_some() {
                        bail!("duplicate package-scope type export `{name}`");
                    }
                }
                _ => bail!("component export `{name}` is not an instance, component, or type"),
            }
        }
        Ok(package)
    }

    fn decode_interface<'a>(
        &mut self,
        name: &str,
        imports: &wasmparser::collections::IndexMap<String, ComponentItem>,
        item: &ComponentItem,
        fields: &mut PackageFields<'a>,
    ) -> Result<PackageName> {
        let component_name = self
            .parse_component_name(name)
            .context("expected world name to have an ID form")?;

        let package = match component_name.kind() {
            ComponentNameKind::Interface(name) => name.to_package_name(item)?,
            _ => bail!("expected world name to be fully qualified"),
        };

        for (import_name, ty) in imports.iter() {
            self.register_component_type_import(import_name, ty, &package, fields)
                .with_context(|| format!("failed to process import `{import_name}`"))?;
        }

        let _ = self.register_interface(name, item, fields)?;

        Ok(package)
    }

    /// Processes one import of a wrapping component-type, which is either an
    /// instance for a `use`d interface or a type for a package-scope type.
    fn register_component_type_import(
        &mut self,
        name: &str,
        item: &ComponentItem,
        package: &PackageName,
        fields: &mut PackageFields<'_>,
    ) -> Result<()> {
        match item.ty {
            ComponentEntityType::Type { .. } => {
                self.register_package_type_import(name, item, Some(package), fields)?;
            }
            _ => {
                self.register_import(name, item)?;
            }
        }
        Ok(())
    }

    /// Registers a dependency on the package-scope type named by `name`, a
    /// fully-qualified `namespace:package/name`.
    ///
    /// Package-scope types are structural, so the importer restates the
    /// definition and binds it with an `eq` import rather than supplying an
    /// instance to satisfy it. The restated definition is unified with the type
    /// already decoded for `package`, when the name belongs to it, or with a
    /// lazily created type otherwise. `package` is `None` where no local
    /// definition can be in scope yet, which makes the name necessarily foreign.
    /// Detects a self-import: a root-level type import bound with `eq` to one
    /// of this package's own exported types, named by its fully-qualified
    /// `namespace:package/name`.
    ///
    /// Such an import is emitted for packages without interfaces or worlds,
    /// where it is the only place the package name appears in the binary.
    /// Returns the package name recovered from the import, or `None` when the
    /// import is a foreign package-scope dependency instead.
    fn match_self_package_type_import(
        &mut self,
        name: &str,
        item: &ComponentItem,
        fields: &PackageFields<'_>,
    ) -> Result<Option<PackageName>> {
        let parsed = self.parse_component_name(name)?;
        let owner_name = match parsed.kind() {
            ComponentNameKind::Interface(id) => id,
            _ => return Ok(None),
        };
        let type_name = owner_name.interface().to_string();

        let (referenced, created) = match item.ty {
            ComponentEntityType::Type {
                referenced,
                created,
            } => (referenced, created),
            _ => return Ok(None),
        };

        // The import is a self-import only when its `eq` bound resolves to the
        // same type that this package exported under the import's unqualified
        // label. A foreign dependency's bound is a restated definition that no
        // local export refers to, so it never matches.
        let Some(prev) = find_alias(&self.types, &self.type_map, referenced) else {
            return Ok(None);
        };
        if fields.types.get(&type_name) != Some(&prev) {
            return Ok(None);
        }

        let owner = owner_name.to_package_name(item)?;
        self.type_map.insert(created, prev);
        Ok(Some(owner))
    }

    fn register_package_type_import(
        &mut self,
        name: &str,
        item: &ComponentItem,
        package: Option<&PackageName>,
        fields: &mut PackageFields<'_>,
    ) -> Result<TypeId> {
        let parsed = self.parse_component_name(name)?;
        let owner_name = match parsed.kind() {
            ComponentNameKind::Interface(id) => id,
            _ => bail!("expected type import `{name}` to be fully qualified"),
        };
        let owner = owner_name.to_package_name(item)?;
        let type_name = owner_name.interface().to_string();

        let (referenced, created) = match item.ty {
            ComponentEntityType::Type {
                referenced,
                created,
            } => (referenced, created),
            _ => unreachable!(),
        };
        let referenced = match referenced {
            ComponentAnyTypeId::Defined(ty) => ty,
            // `resource` is excluded from package scope precisely because its
            // bound is abstract and so can't be restated like this.
            _ => bail!("package-scope type `{name}` is not a structural type"),
        };

        let existing = if package == Some(&owner) {
            fields.types.get(&type_name).copied()
        } else {
            None
        }
        .or_else(|| {
            self.foreign_packages
                .get(&owner.to_string())
                .and_then(|pkg| pkg.types.get(&type_name).copied())
        });

        let id = match existing {
            Some(id) => {
                // Walk the restated definition to unify its anonymous inner
                // types with those of the original definition, the same way the
                // types of a `use`d interface are unified.
                let types = self.types;
                self.register_defined(id, &types[referenced])?;
                let prev = self.type_map.insert(created, id);
                assert!(prev.is_none());
                id
            }

            // Nothing has declared this definition yet, so fill it in here.
            // This is the only view available when a definition is decoded on
            // its own, such as a `world` out of a `component-type` custom
            // section, and it leaves the owning package with just the slice of
            // types this resolve needs.
            None => {
                let id = self.register_type_export(&type_name, item, TypeOwner::None)?;
                let package = self
                    .foreign_packages
                    .entry(owner.to_string())
                    .or_insert_with(|| Package {
                        name: owner.clone(),
                        docs: Default::default(),
                        interfaces: Default::default(),
                        worlds: Default::default(),
                        types: Default::default(),
                    });
                package.types.insert(type_name, id);
                id
            }
        };

        Ok(id)
    }

    fn decode_world<'a>(
        &mut self,
        name: &str,
        item: &ComponentItem,
        fields: &mut PackageFields<'a>,
    ) -> Result<PackageName> {
        let ty = match item.ty {
            ComponentEntityType::Component(ty) => &self.types[ty],
            _ => bail!("cannot represent this component in WIT: export `{name}` is not a world"),
        };
        let kebab_name = self
            .parse_component_name(name)
            .context("expected world name to have an ID form")?;

        let package = match kebab_name.kind() {
            ComponentNameKind::Interface(name) => name.to_package_name(item)?,
            _ => bail!("expected world name to be fully qualified"),
        };

        let _ = self.register_world(name, ty, &package, fields)?;

        Ok(package)
    }

    fn decode_component_import<'a>(
        &mut self,
        name: &str,
        item: &ComponentItem,
        world: WorldId,
        package: &mut PackageFields<'a>,
    ) -> Result<()> {
        log::debug!("decoding component import `{name}`");
        let owner = TypeOwner::World(world);
        let (name, item) = match item.ty {
            ComponentEntityType::Instance(_) => self
                .decode_world_instance(name, item, package)
                .with_context(|| format!("failed to decode WIT from import `{name}`"))?,
            ComponentEntityType::Func(_) => {
                let func = self
                    .convert_function(name, item, owner)
                    .with_context(|| format!("failed to decode function from import `{name}`"))?;
                (WorldKey::Name(name.to_string()), WorldItem::Function(func))
            }
            ComponentEntityType::Type { .. } => {
                let id = self
                    .register_type_export(name, item, owner)
                    .with_context(|| format!("failed to decode type from export `{name}`"))?;
                (
                    WorldKey::Name(name.to_string()),
                    WorldItem::Type {
                        id,
                        span: Default::default(),
                    },
                )
            }
            // All other imports do not form part of the component's world
            _ => return Ok(()),
        };
        self.resolve.worlds[world].imports.insert(name, item);
        Ok(())
    }

    fn decode_component_export<'a>(
        &mut self,
        name: &str,
        item: &ComponentItem,
        world: WorldId,
        package: &mut PackageFields<'a>,
    ) -> Result<()> {
        log::debug!("decoding component export `{name}`");
        let (name, item) = match item.ty {
            ComponentEntityType::Func(_) => {
                let func = self
                    .convert_function(name, item, TypeOwner::World(world))
                    .with_context(|| format!("failed to decode function from export `{name}`"))?;

                (WorldKey::Name(name.to_string()), WorldItem::Function(func))
            }
            ComponentEntityType::Instance(_) => self
                .decode_world_instance(name, item, package)
                .with_context(|| format!("failed to decode WIT from export `{name}`"))?,
            _ => {
                bail!("component export `{name}` was not a function or instance")
            }
        };
        self.resolve.worlds[world].exports.insert(name, item);
        Ok(())
    }

    /// Decodes a component instance import/export name into a
    /// `(WorldKey, WorldItem)` pair.
    ///
    /// Handles three name forms:
    /// - `ns:pkg/iface` — qualified interface name, keyed by `InterfaceId`
    /// - `plain-name` — unqualified name for an inline or local interface
    /// - `plain-name (implements "...")` - reference to a preexisting interface
    ///   elsewhere
    fn decode_world_instance<'a>(
        &mut self,
        name: &str,
        item: &ComponentItem,
        package: &mut PackageFields<'a>,
    ) -> Result<(WorldKey, WorldItem)> {
        let (key, id) = match &item.implements {
            Some(i) => {
                let id = self.register_import(i, item)?;
                (WorldKey::Name(name.to_string()), id)
            }
            None => match self.parse_component_name(name)?.kind() {
                ComponentNameKind::Interface(i) => {
                    let id = self.register_import(i.as_str(), item)?;
                    (WorldKey::Interface(id), id)
                }
                _ => self.register_interface(name, item, package)?,
            },
        };
        Ok((
            key,
            WorldItem::Interface {
                id,
                stability: Default::default(),
                docs: Default::default(),
                span: Default::default(),
                external_id: item.external_id.clone(),
            },
        ))
    }

    /// Registers that the `name` provided is either imported interface from a
    /// foreign package or  referencing a previously defined interface in this
    /// package.
    ///
    /// This function will internally ensure that `name` is well-structured and
    /// will fill in any information as necessary. For example with a foreign
    /// dependency the foreign package structure, types, etc, all need to be
    /// created. For a local dependency it's instead ensured that all the types
    /// line up with the previous definitions.
    fn register_import(&mut self, name: &str, item: &ComponentItem) -> Result<InterfaceId> {
        let ty = match item.ty {
            ComponentEntityType::Instance(idx) => &self.types[idx],
            _ => bail!("import `{name}` is not an instance"),
        };
        let (is_local, interface) = match self.named_interfaces.get(name) {
            Some(id) => (true, *id),
            None => (false, self.extract_dep_interface(name, item)?),
        };
        let owner = TypeOwner::Interface(interface);
        let iface = name;
        for (name, item) in ty.exports.iter() {
            log::debug!("decoding import instance export `{name}`");
            match item.ty {
                ComponentEntityType::Type {
                    referenced,
                    created,
                } => {
                    match self.resolve.interfaces[interface]
                        .types
                        .get(name.as_str())
                        .copied()
                    {
                        // If this name is already defined as a type in the
                        // specified interface then that's ok. For package-local
                        // interfaces that's expected since the interface was
                        // fully defined. For remote interfaces it means we're
                        // using something that was already used elsewhere. In
                        // both cases continue along.
                        //
                        // Notably for the remotely defined case this will also
                        // walk over the structure of the type and register
                        // internal wasmparser ids with wit-parser ids. This is
                        // necessary to ensure that anonymous types like
                        // `list<u8>` defined in original definitions are
                        // unified with anonymous types when duplicated inside
                        // of worlds. Overall this prevents, for example, extra
                        // `list<u8>` types from popping up when decoding. This
                        // is not strictly necessary but assists with
                        // roundtripping assertions during fuzzing.
                        Some(id) => {
                            log::debug!("type already exist");
                            self.check_type_origin_agrees(interface, iface, id, name, referenced)?;
                            match referenced {
                                ComponentAnyTypeId::Defined(ty) => {
                                    self.register_defined(id, &self.types[ty])?;
                                }
                                ComponentAnyTypeId::Resource(_) => {}
                                _ => bail!(
                                    "cannot represent this component in WIT: type `{name}` is a \
                                     component, instance or function type"
                                ),
                            }
                            // Imports sharing an instance type see the same
                            // `created` again, which is fine if it's for the
                            // same type of the same interface.
                            let prev = self.type_map.insert(created, id);
                            // `created` should map to either a new type `id` or an already known,
                            // exactly the same `id`.
                            ensure!(
                                prev.is_none() || prev == Some(id),
                                "type export `{name}` was already mapped to a different type",
                            );
                        }

                        // If the name is not defined, however, then there's two
                        // possibilities:
                        //
                        // * For package-local interfaces this is an error
                        //   because the package-local interface defined
                        //   everything already and this is referencing
                        //   something that isn't defined.
                        //
                        // * For remote interfaces they're never fully declared
                        //   so it's lazily filled in here. This means that the
                        //   view of remote interfaces ends up being the minimal
                        //   slice needed for this resolve, which is what's
                        //   intended.
                        None => {
                            if is_local {
                                bail!("instance type export `{name}` not defined in interface");
                            }
                            let id = self.register_type_export(name.as_str(), item, owner)?;
                            let prev = self.resolve.interfaces[interface]
                                .types
                                .insert(name.to_string(), id);
                            ensure!(
                                prev.is_none(),
                                "type export `{name}` is already defined in this interface",
                            );
                        }
                    }
                }

                // This has similar logic to types above where we lazily fill in
                // functions for remote dependencies and otherwise assert
                // they're already defined for local dependencies.
                ComponentEntityType::Func(_) => {
                    if self.resolve.interfaces[interface]
                        .functions
                        .contains_key(name.as_str())
                    {
                        // TODO: should ideally verify that function signatures
                        // match.
                        continue;
                    }
                    if is_local {
                        bail!("instance function export `{name}` not defined in interface");
                    }
                    let func = self.convert_function(name.as_str(), item, owner)?;
                    self.check_function_kind_agrees(interface, iface, name, &func)?;
                    let prev = self.resolve.interfaces[interface]
                        .functions
                        .insert(name.to_string(), func);
                    ensure!(
                        prev.is_none(),
                        "function export `{name}` is already defined in this interface",
                    );
                }

                _ => bail!("instance type export `{name}` is not a type"),
            }
        }

        Ok(interface)
    }

    /// Returns whether `ty` is a named type of an interface other than
    /// `interface`, meaning that `interface` can only refer to it via a `use`.
    fn is_from_other_interface(&self, ty: TypeId, interface: InterfaceId) -> bool {
        let ty = &self.resolve.types[ty];
        ty.name.is_some() && matches!(ty.owner, TypeOwner::Interface(i) if i != interface)
    }

    /// Checks that this use of `interface` takes its type `name` from the same
    /// place as the use that first defined it.
    ///
    /// Decoding merges every use of an interface into one, and the type
    /// recorded for `name` (`existing`) keeps whatever `use` the first use of
    /// the interface had.
    fn check_type_origin_agrees(
        &self,
        interface: InterfaceId,
        iface: &str,
        existing: TypeId,
        name: &str,
        referenced: ComponentAnyTypeId,
    ) -> Result<()> {
        let used_here = find_alias(&self.types, &self.type_map, referenced)
            .filter(|t| self.is_from_other_interface(*t, interface));
        let used_before = match self.resolve.types[existing].kind {
            TypeDefKind::Type(Type::Id(t)) if self.is_from_other_interface(t, interface) => Some(t),
            _ => None,
        };
        if used_here != used_before {
            bail!(
                "cannot represent this component in WIT: uses of interface \
                 `{iface}` disagree on where its type `{name}` comes from"
            );
        }
        Ok(())
    }

    /// Checks that `func`, a function of `interface` being added lazily, doesn't
    /// clash in WIT with one an earlier use of `interface` already added.
    ///
    /// The `functions` map is keyed by the core wasm name, so the
    /// "already defined" check on insertion only catches two uses with the very
    /// same name. Different kinds of function have different core names but can
    /// share one name in WIT, e.g. `[method]r.f` and `[static]r.f` are both `f`
    /// on resource `r`. Merging uses of an interface can combine them, and
    /// that is only a problem later: nothing fails on the merged `Resolve`, but
    /// its WIT would have two functions `f` on `r`. So it has to be caught here,
    /// while the uses are still being merged. A getter and a setter of one name
    /// are fine together.
    fn check_function_kind_agrees(
        &self,
        interface: InterfaceId,
        iface: &str,
        name: &str,
        func: &Function,
    ) -> Result<()> {
        let wit_name = |f: &Function| {
            let setter = matches!(
                f.kind,
                FunctionKind::Setter
                    | FunctionKind::MethodSetter(_)
                    | FunctionKind::StaticSetter(_)
            );
            (f.kind.resource(), f.item_name().to_string(), setter)
        };
        let functions = &self.resolve.interfaces[interface].functions;
        if functions.values().any(|f| wit_name(f) == wit_name(func)) {
            bail!(
                "cannot represent this component in WIT: uses of interface `{iface}` \
                 disagree on what kind of function `{name}` is"
            );
        }
        Ok(())
    }

    /// This will parse the `name_string` as a component model ID string and
    /// ensure that there's an `InterfaceId` corresponding to its components.
    fn extract_dep_interface(
        &mut self,
        name_string: &str,
        item: &ComponentItem,
    ) -> Result<InterfaceId> {
        let name = crate::parse_component_name(name_string)?;
        let name = match name.kind() {
            ComponentNameKind::Interface(name) => name,
            _ => bail!("package name is not a valid id: {name_string}"),
        };
        let package_name = name.to_package_name(item)?;
        // Lazily create a `Package` as necessary, along with the interface.
        let package = self
            .foreign_packages
            .entry(package_name.to_string())
            .or_insert_with(|| Package {
                name: package_name.clone(),
                docs: Default::default(),
                interfaces: Default::default(),
                worlds: Default::default(),
                types: Default::default(),
            });
        let interface = *package
            .interfaces
            .entry(name.interface().to_string())
            .or_insert_with(|| {
                self.resolve.interfaces.alloc(Interface {
                    name: Some(name.interface().to_string()),
                    docs: Default::default(),
                    types: IndexMap::default(),
                    functions: IndexMap::default(),
                    package: None,
                    stability: Default::default(),
                    span: Default::default(),
                    clone_of: None,
                })
            });

        // Record a mapping of which foreign package this interface belongs to
        self.iface_to_package_index.insert(
            interface,
            self.foreign_packages
                .get_index_of(&package_name.to_string())
                .context("foreign package not registered")?,
        );
        Ok(interface)
    }

    /// A general-purpose helper function to translate a component instance
    /// into a WIT interface.
    ///
    /// This is one of the main workhorses of this module. This handles
    /// interfaces both at the type level, for concrete components, and
    /// internally within worlds as well.
    ///
    /// The `name` provided is the contextual ID or name of the interface. This
    /// could be a kebab-name in the case of a world import or export or it can
    /// also be an ID. This is used to guide insertion into various maps.
    ///
    /// The `ty` provided is the actual component type being decoded.
    ///
    /// The `package` is where to insert the final interface if `name` is an ID
    /// meaning it's registered as a named standalone item within the package.
    fn register_interface<'a>(
        &mut self,
        name: &str,
        item: &ComponentItem,
        package: &mut PackageFields<'a>,
    ) -> Result<(WorldKey, InterfaceId)> {
        let ty = match item.ty {
            ComponentEntityType::Instance(i) => &self.types[i],
            _ => bail!("`{name}` is not an instance"),
        };
        // If this interface's name is already known then that means this is an
        // interface that's both imported and exported.  Use `register_import`
        // to draw connections between types and this interface's types.
        if self.named_interfaces.contains_key(name) {
            let id = self.register_import(name, item)?;
            return Ok((WorldKey::Interface(id), id));
        }

        // If this is a bare kebab-name for an interface then the interface's
        // listed name is `None` and the name goes out through the key.
        // Otherwise this name is extracted from `name` interpreted as an ID.
        let interface_name = self.extract_interface_name_from_component_name(name)?;

        let mut interface = Interface {
            name: interface_name.clone(),
            docs: Default::default(),
            types: IndexMap::default(),
            functions: IndexMap::default(),
            package: None,
            stability: Default::default(),
            span: Default::default(),
            clone_of: None,
        };

        let owner = TypeOwner::Interface(self.resolve.interfaces.next_id());
        for (name, item) in ty.exports.iter() {
            match item.ty {
                ComponentEntityType::Type { .. } => {
                    let ty = self
                        .register_type_export(name.as_str(), item, owner)
                        .with_context(|| format!("failed to register type export '{name}'"))?;
                    let prev = interface.types.insert(name.to_string(), ty);
                    ensure!(prev.is_none(), "type `{name}` is defined twice");
                }

                ComponentEntityType::Func(_) => {
                    let func = self
                        .convert_function(name.as_str(), item, owner)
                        .with_context(|| format!("failed to convert function '{name}'"))?;
                    let prev = interface.functions.insert(name.to_string(), func);
                    ensure!(prev.is_none(), "function `{name}` is defined twice");
                }
                _ => bail!("instance type export `{name}` is not a type or function"),
            };
        }
        let id = self.resolve.interfaces.alloc(interface);
        let key = match interface_name {
            // If this interface is named then it's part of the package, so
            // insert it. Additionally register it in `named_interfaces` so
            // further use comes back to this original definition.
            Some(interface_name) => {
                let prev = package.interfaces.insert(interface_name, id);
                if prev.is_some() {
                    bail!(
                        "cannot represent this component in WIT: interface `{name}` has the same \
                         name as another interface in its package"
                    );
                }
                let prev = self.named_interfaces.insert(name.to_string(), id);
                ensure!(prev.is_none(), "interface `{name}` is defined twice");
                WorldKey::Interface(id)
            }

            // If this interface isn't named then its key is always a
            // kebab-name.
            None => WorldKey::Name(name.to_string()),
        };
        Ok((key, id))
    }

    fn parse_component_name(&self, name: &str) -> Result<ComponentName> {
        crate::parse_component_name(name)
            .with_context(|| format!("cannot extract item name from: {name}"))
    }

    fn extract_interface_name_from_component_name(&self, name: &str) -> Result<Option<String>> {
        let component_name = self.parse_component_name(name)?;
        match component_name.kind() {
            ComponentNameKind::Interface(name) => Ok(Some(name.interface().to_string())),
            ComponentNameKind::Plain(name) if name.is_bare() => Ok(None),
            _ => bail!("cannot extract item name from: {name}"),
        }
    }

    fn register_type_export(
        &mut self,
        name: &str,
        item: &ComponentItem,
        owner: TypeOwner,
    ) -> Result<TypeId> {
        // A WIT type has a plain name, not one like `a:b/c` or `[method]r.f`.
        match self.parse_component_name(name)?.kind() {
            ComponentNameKind::Plain(n) if n.is_bare() => {}
            _ => bail!(
                "cannot represent this component in WIT: type `{name}` doesn't have a plain name"
            ),
        }
        let (referenced, created) = match item.ty {
            ComponentEntityType::Type {
                referenced,
                created,
            } => (referenced, created),
            _ => bail!("`{name}` is not a type"),
        };
        let kind = match find_alias(&self.types, &self.type_map, referenced) {
            // If this `TypeId` points to a type which has
            // previously been defined, meaning we're aliasing a
            // prior definition.
            Some(prev) => {
                log::debug!("type export for `{name}` is an alias");
                // An interface can only `use` types from other interfaces.
                // Anything else, such as a type the world imports or an
                // anonymous type, has no WIT form, and code reading a
                // `Resolve` assumes it can't happen: `type_interface_dep`
                // panics on it, which `finish` reaches for interfaces in
                // foreign packages, and the WIT printer panics on it for
                // interfaces defined in a world. Catch it here, where the
                // `use` is created, so that both are covered.
                if matches!(owner, TypeOwner::Interface(_))
                    && !matches!(self.resolve.types[prev].owner, TypeOwner::Interface(_))
                {
                    bail!(
                        "cannot represent this component in WIT: type `{name}` refers to a \
                         type that isn't defined in an interface"
                    );
                }
                TypeDefKind::Type(Type::Id(prev))
            }

            // ... or this `TypeId`'s source definition has never
            // been seen before, so declare the full type.
            None => {
                log::debug!("type export for `{name}` is a new type");
                match referenced {
                    ComponentAnyTypeId::Defined(ty) => self
                        .convert_defined(&self.types[ty])
                        .context("failed to convert unaliased type")?,
                    ComponentAnyTypeId::Resource(_) => TypeDefKind::Resource,
                    _ => bail!(
                        "cannot represent this component in WIT: type `{name}` is a component, \
                         instance or function type"
                    ),
                }
            }
        };
        let ty = self.resolve.types.alloc(TypeDef {
            name: Some(name.to_string()),
            kind,
            docs: Default::default(),
            stability: Default::default(),
            owner,
            span: Default::default(),
            external_id: item.external_id.clone(),
        });

        // If this is a resource then doubly-register it in `self.resources` so
        // the ID allocated here can be looked up via name later on during
        // `convert_function`.
        if let TypeDefKind::Resource = self.resolve.types[ty].kind {
            let prev = self
                .resources
                .entry(owner)
                .or_insert(HashMap::new())
                .insert(name.to_string(), ty);
            ensure!(prev.is_none(), "resource `{name}` is defined twice");
        }

        // A duplicate mapping here comes from a valid component that WIT cannot
        // represent (for example an imported resource re-exported under a new
        // name), not an internal invariant, so report it instead of asserting.
        let prev = self.type_map.insert(created, ty);
        if prev.is_some() {
            bail!(
                "cannot represent this component in WIT: the type `{name}` appears \
                 more than once (for example, when an imported instance is \
                 re-exported under a new name)"
            );
        }
        // An import cannot refer to the alias an export introduces, so a
        // self-describing package binds `eq` to the underlying definition.
        // Remember that definition so the import still resolves to this type.
        if referenced != created {
            self.type_map.entry(referenced).or_insert(ty);
        }
        Ok(ty)
    }

    fn register_world<'a>(
        &mut self,
        name: &str,
        ty: &ComponentType,
        package_name: &PackageName,
        package: &mut PackageFields<'a>,
    ) -> Result<WorldId> {
        let name = self
            .extract_interface_name_from_component_name(name)?
            .context("expected world name to have an ID form")?;
        let mut world = World {
            name: name.clone(),
            docs: Default::default(),
            imports: Default::default(),
            exports: Default::default(),
            includes: Default::default(),
            package: None,
            stability: Default::default(),
            span: Default::default(),
        };

        let owner = TypeOwner::World(self.resolve.worlds.next_id());
        for (name, item) in ty.imports.iter() {
            let (name, item) = match item.ty {
                ComponentEntityType::Instance(_) => {
                    self.decode_world_instance(name, item, package)?
                }
                // A fully-qualified name here is a package-scope type the world
                // depends on, which is not an item of the world itself. A plain
                // name is a type the world defines.
                ComponentEntityType::Type { .. } if is_qualified_name(name) => {
                    self.register_package_type_import(name, item, Some(package_name), package)?;
                    continue;
                }
                ComponentEntityType::Type { .. } => {
                    let ty = self.register_type_export(name.as_str(), item, owner)?;
                    (
                        WorldKey::Name(name.to_string()),
                        WorldItem::Type {
                            id: ty,
                            span: Default::default(),
                        },
                    )
                }
                ComponentEntityType::Func(_) => {
                    let func = self.convert_function(name.as_str(), item, owner)?;
                    (WorldKey::Name(name.to_string()), WorldItem::Function(func))
                }
                _ => bail!("component import `{name}` is not an instance, func, or type"),
            };
            world.imports.insert(name, item);
        }

        for (name, item) in ty.exports.iter() {
            let (name, item) = match item.ty {
                ComponentEntityType::Instance(_) => {
                    self.decode_world_instance(name, item, package)?
                }

                ComponentEntityType::Func(_) => {
                    let func = self.convert_function(name.as_str(), item, owner)?;
                    (WorldKey::Name(name.to_string()), WorldItem::Function(func))
                }

                _ => bail!("component export `{name}` is not an instance or function"),
            };
            world.exports.insert(name, item);
        }
        let id = self.resolve.worlds.alloc(world);
        let prev = package.worlds.insert(name.clone(), id);
        if prev.is_some() {
            bail!(
                "cannot represent this component in WIT: world `{name}` has the same name as \
                 another world in its package"
            );
        }
        Ok(id)
    }

    fn convert_function(
        &mut self,
        name: &str,
        item: &ComponentItem,
        owner: TypeOwner,
    ) -> Result<Function> {
        let ty = match item.ty {
            ComponentEntityType::Func(i) => &self.types[i],
            _ => bail!("`{name}` is not a function"),
        };
        let name = crate::parse_component_name(name)?;
        let params = ty
            .params
            .iter()
            .map(|(name, ty)| {
                Ok(Param {
                    name: name.to_string(),
                    ty: self.convert_valtype(ty)?,
                    span: Default::default(),
                })
            })
            .collect::<Result<Vec<_>>>()
            .context("failed to convert params")?;
        let result = match &ty.result {
            Some(ty) => Some(
                self.convert_valtype(ty)
                    .context("failed to convert anonymous result type")?,
            ),
            None => None,
        };
        Ok(Function {
            docs: Default::default(),
            stability: Default::default(),
            external_id: item.external_id.clone(),
            kind: match name.kind() {
                ComponentNameKind::Plain(plain) => {
                    if plain.accessor.is_some() && ty.async_ {
                        bail!("function `{name}` is an async accessor (should be impossible)");
                    }

                    match plain.resource_func {
                        None => match plain.accessor {
                            None => {
                                if ty.async_ {
                                    FunctionKind::AsyncFreestanding
                                } else {
                                    FunctionKind::Freestanding
                                }
                            }
                            Some(ComponentAccessorKind::Get) => FunctionKind::Getter,
                            Some(ComponentAccessorKind::Set) => FunctionKind::Setter,
                        },

                        Some(resource_func) => {
                            let Some(resource) = plain.resource() else {
                                bail!("function `{name}` has no resource (should be impossible)");
                            };
                            let Some(&resource) = self
                                .resources
                                .get(&owner)
                                .and_then(|resources| resources.get(resource.as_str()))
                            else {
                                bail!(
                                    "cannot represent this component in WIT: function `{name}` \
                                     is not next to the definition of its resource `{resource}`"
                                );
                            };

                            match (resource_func, plain.accessor) {
                                (ResourceFuncKind::Constructor, None) => {
                                    FunctionKind::Constructor(resource)
                                }
                                (ResourceFuncKind::Constructor, Some(_)) => {
                                    bail!(
                                        "function `{name}` is a constructor with an accessor \
                                         (should be impossible)"
                                    );
                                }

                                (ResourceFuncKind::Method, None) => {
                                    if ty.async_ {
                                        FunctionKind::AsyncMethod(resource)
                                    } else {
                                        FunctionKind::Method(resource)
                                    }
                                }
                                (ResourceFuncKind::Method, Some(ComponentAccessorKind::Get)) => {
                                    FunctionKind::MethodGetter(resource)
                                }
                                (ResourceFuncKind::Method, Some(ComponentAccessorKind::Set)) => {
                                    FunctionKind::MethodSetter(resource)
                                }

                                (ResourceFuncKind::Static, None) => {
                                    if ty.async_ {
                                        FunctionKind::AsyncStatic(resource)
                                    } else {
                                        FunctionKind::Static(resource)
                                    }
                                }
                                (ResourceFuncKind::Static, Some(ComponentAccessorKind::Get)) => {
                                    FunctionKind::StaticGetter(resource)
                                }
                                (ResourceFuncKind::Static, Some(ComponentAccessorKind::Set)) => {
                                    FunctionKind::StaticSetter(resource)
                                }
                            }
                        }
                    }
                }

                // Functions can't have ID-based names in WIT.
                ComponentNameKind::Interface(_) => bail!(
                    "cannot represent this component in WIT: function `{name}` has an interface's \
                     name"
                ),
            },

            // Note that this name includes "name mangling" such as
            // `[method]foo.bar` which is intentional. The `FunctionKind`
            // discriminant calculated above indicates how to interpret this
            // name.
            name: name.to_string(),
            params,
            result,
            span: Default::default(),
        })
    }

    fn convert_valtype(&mut self, ty: &ComponentValType) -> Result<Type> {
        let id = match ty {
            ComponentValType::Primitive(ty) => return Ok(self.convert_primitive(*ty)),
            ComponentValType::Type(id) => *id,
        };

        // Don't create duplicate types for anything previously created.
        let key: ComponentAnyTypeId = id.into();
        if let Some(ret) = self.type_map.get(&key) {
            return Ok(Type::Id(*ret));
        }

        // Otherwise create a new `TypeDef` without a name since this is an
        // anonymous valtype. Note that this is invalid for some types so return
        // errors on those types, but eventually the `bail!` here  is
        // more-or-less unreachable due to expected validation to be added to
        // the component model binary format itself.
        let def = &self.types[id];
        let kind = self.convert_defined(def)?;
        match &kind {
            TypeDefKind::Type(_)
            | TypeDefKind::List(_)
            | TypeDefKind::Map(_, _)
            | TypeDefKind::FixedLengthList(..)
            | TypeDefKind::Tuple(_)
            | TypeDefKind::Option(_)
            | TypeDefKind::Result(_)
            | TypeDefKind::Handle(_)
            | TypeDefKind::Future(_)
            | TypeDefKind::Stream(_) => {}

            TypeDefKind::Resource
            | TypeDefKind::Record(_)
            | TypeDefKind::Enum(_)
            | TypeDefKind::Variant(_)
            | TypeDefKind::Flags(_) => {
                bail!("unexpected unnamed type of kind '{}'", kind.as_str());
            }
            TypeDefKind::Unknown => bail!("unexpected unknown type"),
        }
        let ty = self.resolve.types.alloc(TypeDef {
            name: None,
            docs: Default::default(),
            stability: Default::default(),
            owner: TypeOwner::None,
            kind,
            span: Default::default(),
            external_id: None,
        });
        let prev = self.type_map.insert(id.into(), ty);
        ensure!(prev.is_none(), "anonymous type was already decoded");
        Ok(Type::Id(ty))
    }

    /// Converts a wasmparser `ComponentDefinedType`, the definition of a type
    /// in the component model, to a WIT `TypeDefKind` to get inserted into the
    /// types arena by the caller.
    fn convert_defined(&mut self, ty: &ComponentDefinedType) -> Result<TypeDefKind> {
        match ty {
            ComponentDefinedType::Primitive(t) => Ok(TypeDefKind::Type(self.convert_primitive(*t))),

            ComponentDefinedType::List { element, .. } => {
                let t = self.convert_valtype(element)?;
                Ok(TypeDefKind::List(t))
            }

            ComponentDefinedType::Map { key, value, .. } => {
                let k = self.convert_valtype(key)?;
                let v = self.convert_valtype(value)?;
                Ok(TypeDefKind::Map(k, v))
            }

            ComponentDefinedType::FixedLengthList {
                element, length, ..
            } => {
                let t = self.convert_valtype(element)?;
                Ok(TypeDefKind::FixedLengthList(t, *length))
            }

            ComponentDefinedType::Tuple(t) => {
                let types = t
                    .types
                    .iter()
                    .map(|t| self.convert_valtype(t))
                    .collect::<Result<_>>()?;
                Ok(TypeDefKind::Tuple(Tuple { types }))
            }

            ComponentDefinedType::Option { ty, .. } => {
                let t = self.convert_valtype(ty)?;
                Ok(TypeDefKind::Option(t))
            }

            ComponentDefinedType::Result { ok, err, .. } => {
                let ok = match ok {
                    Some(t) => Some(self.convert_valtype(t)?),
                    None => None,
                };
                let err = match err {
                    Some(t) => Some(self.convert_valtype(t)?),
                    None => None,
                };
                Ok(TypeDefKind::Result(Result_ { ok, err }))
            }

            ComponentDefinedType::Record(r) => {
                let fields = r
                    .fields
                    .iter()
                    .map(|(name, ty)| {
                        Ok(Field {
                            name: name.to_string(),
                            ty: self.convert_valtype(ty).with_context(|| {
                                format!("failed to convert record field '{name}'")
                            })?,
                            docs: Default::default(),
                            span: Default::default(),
                        })
                    })
                    .collect::<Result<_>>()?;
                Ok(TypeDefKind::Record(Record { fields }))
            }

            ComponentDefinedType::Variant(v) => {
                let cases = v
                    .cases
                    .iter()
                    .map(|(name, case)| {
                        Ok(Case {
                            name: name.to_string(),
                            ty: match &case.ty {
                                Some(ty) => Some(self.convert_valtype(ty)?),
                                None => None,
                            },
                            docs: Default::default(),
                            span: Default::default(),
                        })
                    })
                    .collect::<Result<_>>()?;
                Ok(TypeDefKind::Variant(Variant { cases }))
            }

            ComponentDefinedType::Flags(f) => {
                let flags = f
                    .iter()
                    .map(|name| Flag {
                        name: name.to_string(),
                        docs: Default::default(),
                        span: Default::default(),
                    })
                    .collect();
                Ok(TypeDefKind::Flags(Flags { flags }))
            }

            ComponentDefinedType::Enum(e) => {
                let cases = e
                    .iter()
                    .cloned()
                    .map(|name| EnumCase {
                        name: name.into(),
                        docs: Default::default(),
                        span: Default::default(),
                    })
                    .collect();
                Ok(TypeDefKind::Enum(Enum { cases }))
            }

            ComponentDefinedType::Own(id) => {
                let key: ComponentAnyTypeId = (*id).into();
                let id = *self
                    .type_map
                    .get(&key)
                    .context("handle to an unknown resource")?;
                Ok(TypeDefKind::Handle(Handle::Own(id)))
            }

            ComponentDefinedType::Borrow(id) => {
                let key: ComponentAnyTypeId = (*id).into();
                let id = *self
                    .type_map
                    .get(&key)
                    .context("handle to an unknown resource")?;
                Ok(TypeDefKind::Handle(Handle::Borrow(id)))
            }

            ComponentDefinedType::Future { ty, .. } => Ok(TypeDefKind::Future(
                ty.as_ref().map(|ty| self.convert_valtype(ty)).transpose()?,
            )),

            ComponentDefinedType::Stream { ty, .. } => Ok(TypeDefKind::Stream(
                ty.as_ref().map(|ty| self.convert_valtype(ty)).transpose()?,
            )),
        }
    }

    fn convert_primitive(&self, ty: PrimitiveValType) -> Type {
        match ty {
            PrimitiveValType::U8 => Type::U8,
            PrimitiveValType::S8 => Type::S8,
            PrimitiveValType::U16 => Type::U16,
            PrimitiveValType::S16 => Type::S16,
            PrimitiveValType::U32 => Type::U32,
            PrimitiveValType::S32 => Type::S32,
            PrimitiveValType::U64 => Type::U64,
            PrimitiveValType::S64 => Type::S64,
            PrimitiveValType::Bool => Type::Bool,
            PrimitiveValType::Char => Type::Char,
            PrimitiveValType::String => Type::String,
            PrimitiveValType::F32 => Type::F32,
            PrimitiveValType::F64 => Type::F64,
            PrimitiveValType::ErrorContext => Type::ErrorContext,
        }
    }

    fn register_defined(&mut self, id: TypeId, def: &ComponentDefinedType) -> Result<()> {
        Registrar {
            types: &self.types,
            type_map: &mut self.type_map,
            resolve: &self.resolve,
        }
        .defined(id, def)
    }

    /// Completes the decoding of this resolve by finalizing all packages into
    /// their topological ordering within the returned `Resolve`.
    ///
    /// Takes the root package as an argument to insert.
    fn finish(mut self, package: Package) -> Result<(Resolve, PackageId)> {
        // Build a topological ordering is then calculated by visiting all the
        // transitive dependencies of packages.
        let mut order = IndexSet::default();
        let mut visiting = HashSet::new();
        for i in 0..self.foreign_packages.len() {
            self.visit_package(i, &mut order, &mut visiting)?;
        }

        // Using the topological ordering create a temporary map from
        // index-in-`foreign_packages` to index-in-`order`
        let mut idx_to_pos = vec![0; self.foreign_packages.len()];
        for (pos, idx) in order.iter().enumerate() {
            idx_to_pos[*idx] = pos;
        }
        // .. and then using `idx_to_pos` sort the `foreign_packages` array based
        // on the position it's at in the topological ordering
        let mut deps = mem::take(&mut self.foreign_packages)
            .into_iter()
            .enumerate()
            .collect::<Vec<_>>();
        deps.sort_by_key(|(idx, _)| idx_to_pos[*idx]);

        // .. and finally insert the packages, in their final topological
        // ordering, into the returned array.
        for (_idx, (_url, pkg)) in deps {
            self.insert_package(pkg)?;
        }

        let id = self.insert_package(package)?;
        ensure!(
            self.resolve.worlds.iter().all(|(_, w)| w.package.is_some()),
            "a world isn't in any package"
        );
        ensure!(
            self.resolve
                .interfaces
                .iter()
                .all(|(_, i)| i.package.is_some()),
            "an interface isn't in any package"
        );
        Ok((self.resolve, id))
    }

    fn insert_package(&mut self, package: Package) -> Result<PackageId> {
        let Package {
            name,
            interfaces,
            worlds,
            types,
            docs,
        } = package;

        // Most of the time the `package` being inserted is not already present
        // in `self.resolve`, but in the case of the top-level `decode_world`
        // function this isn't the case. This shouldn't in general be a problem
        // so union-up the packages here while asserting that nothing gets
        // replaced by accident which would indicate a bug.
        let pkg = match self.resolve.package_names.get(&name) {
            Some(id) => *id,
            None => {
                let id = self.resolve.packages.alloc(Package {
                    name: name.clone(),
                    interfaces: Default::default(),
                    worlds: Default::default(),
                    types: Default::default(),
                    docs,
                });
                self.resolve.package_names.insert(name, id);
                id
            }
        };

        for (name, id) in interfaces {
            let prev = self.resolve.packages[pkg]
                .interfaces
                .insert(name.clone(), id);
            if prev.is_some() {
                bail!(
                    "cannot represent this component in WIT: interface `{name}` is both imported \
                     from and defined by package `{}`",
                    self.resolve.packages[pkg].name
                );
            }
            self.resolve.interfaces[id].package = Some(pkg);
        }

        for (name, id) in worlds {
            // Interfaces and worlds share one namespace in a package.
            if self.resolve.packages[pkg].interfaces.contains_key(&name) {
                bail!(
                    "cannot represent this component in WIT: world `{name}` has the same name as \
                     an interface in package `{}`",
                    self.resolve.packages[pkg].name
                );
            }
            let prev = self.resolve.packages[pkg].worlds.insert(name.clone(), id);
            ensure!(prev.is_none(), "world `{name}` is defined twice");
            let world = &mut self.resolve.worlds[id];
            world.package = Some(pkg);
            for (name, item) in world.imports.iter().chain(world.exports.iter()) {
                if let WorldKey::Name(_) = name {
                    if let WorldItem::Interface { id, .. } = item {
                        let iface = &mut self.resolve.interfaces[*id];
                        if iface.name.is_none() {
                            iface.package = Some(pkg);
                        }
                    }
                }
            }
        }

        for (name, id) in types {
            let prev = self.resolve.packages[pkg].types.insert(name.clone(), id);
            if prev.is_some() {
                bail!(
                    "cannot represent this component in WIT: type `{name}` is defined more than \
                     once in package `{}`",
                    self.resolve.packages[pkg].name
                );
            }
            self.resolve.types[id].owner = TypeOwner::Package(pkg);
        }

        Ok(pkg)
    }

    fn visit_package(
        &self,
        idx: usize,
        order: &mut IndexSet<usize>,
        visiting: &mut HashSet<usize>,
    ) -> Result<()> {
        if order.contains(&idx) {
            return Ok(());
        }

        let (name, pkg) = self
            .foreign_packages
            .get_index(idx)
            .context("unknown foreign package")?;
        if !visiting.insert(idx) {
            bail!(
                "cannot represent this component in WIT: package `{name}` creates a dependency cycle"
            );
        }
        let interfaces = pkg.interfaces.values().copied().chain(
            pkg.worlds
                .values()
                .flat_map(|w| {
                    let world = &self.resolve.worlds[*w];
                    world.imports.values().chain(world.exports.values())
                })
                .filter_map(|item| match item {
                    WorldItem::Interface { id, .. } => Some(*id),
                    WorldItem::Function(_) | WorldItem::Type { .. } => None,
                }),
        );
        for iface in interfaces {
            for dep in self.resolve.interface_direct_deps(iface) {
                let Some(&dep_idx) = self.iface_to_package_index.get(&dep) else {
                    bail!(
                        "cannot represent this component in WIT: package `{name}` uses a type \
                         from an interface it can't depend on"
                    );
                };
                if dep_idx != idx {
                    self.visit_package(dep_idx, order, visiting)?;
                }
            }
        }

        visiting.remove(&idx);
        ensure!(order.insert(idx), "package `{name}` was visited twice");
        Ok(())
    }
}

/// Consults `type_map` for `id` or anything in its chain of aliases to
/// determine what it maps to. This may bottom out in `None` in the case that
/// this type is just now being defined, but this should otherwise follow chains
/// of aliases to determine what exactly this was a `use` of if it exists.
fn find_alias(
    types: &Types,
    type_map: &HashMap<ComponentAnyTypeId, TypeId>,
    id: ComponentAnyTypeId,
) -> Option<TypeId> {
    let mut prev = None;
    let mut cur = id;
    while prev.is_none() {
        prev = type_map.get(&cur).copied();
        cur = match types.as_ref().peel_alias(cur) {
            Some(next) => next,
            None => break,
        };
    }
    prev
}

/// Helper type to register the structure of a wasm-defined type against a
/// wit-defined type.
struct Registrar<'a> {
    types: &'a Types,
    type_map: &'a mut HashMap<ComponentAnyTypeId, TypeId>,
    resolve: &'a Resolve,
}

impl Registrar<'_> {
    /// Verifies that the wasm structure of `def` matches the wit structure of
    /// `id` and recursively registers types.
    fn defined(&mut self, id: TypeId, def: &ComponentDefinedType) -> Result<()> {
        match def {
            ComponentDefinedType::Primitive(_) => Ok(()),

            ComponentDefinedType::List { element, .. } => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::List(r) => r,
                    // Note that all cases below have this match and the general
                    // idea is that once a type is named or otherwise identified
                    // here there's no need to recurse. The purpose of this
                    // registrar is to build connections for anonymous types
                    // that don't otherwise have a name to ensure that they're
                    // decoded to reuse the same constructs consistently. For
                    // that reason once something is named we can bail out.
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a list"),
                };
                self.valtype(element, ty)
            }

            ComponentDefinedType::Map { key, value, .. } => {
                let (key_ty, value_ty) = match &self.resolve.types[id].kind {
                    TypeDefKind::Map(k, v) => (k, v),
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a map"),
                };
                self.valtype(key, key_ty)?;
                self.valtype(value, value_ty)
            }

            ComponentDefinedType::FixedLengthList {
                element, length, ..
            } => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::FixedLengthList(r, elements2) if elements2 == length => r,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a fixed-length {length} list"),
                };
                self.valtype(element, ty)
            }

            ComponentDefinedType::Tuple(t) => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Tuple(r) => r,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a tuple"),
                };
                if ty.types.len() != t.types.len() {
                    bail!("mismatched number of tuple fields");
                }
                for (a, b) in t.types.iter().zip(ty.types.iter()) {
                    self.valtype(a, b)?;
                }
                Ok(())
            }

            ComponentDefinedType::Option { ty: t, .. } => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Option(r) => r,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected an option"),
                };
                self.valtype(t, ty)
            }

            ComponentDefinedType::Result { ok, err, .. } => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Result(r) => r,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a result"),
                };
                match (ok, &ty.ok) {
                    (Some(a), Some(b)) => self.valtype(a, b)?,
                    (None, None) => {}
                    _ => bail!("disagreement on result structure"),
                }
                match (err, &ty.err) {
                    (Some(a), Some(b)) => self.valtype(a, b)?,
                    (None, None) => {}
                    _ => bail!("disagreement on result structure"),
                }
                Ok(())
            }

            ComponentDefinedType::Record(def) => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Record(r) => r,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a record"),
                };
                if def.fields.len() != ty.fields.len() {
                    bail!("mismatched number of record fields");
                }
                for ((name, ty), field) in def.fields.iter().zip(&ty.fields) {
                    if name.as_str() != field.name {
                        bail!("mismatched field order");
                    }
                    self.valtype(ty, &field.ty)?;
                }
                Ok(())
            }

            ComponentDefinedType::Variant(def) => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Variant(r) => r,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a variant"),
                };
                if def.cases.len() != ty.cases.len() {
                    bail!("mismatched number of variant cases");
                }
                for ((name, ty), case) in def.cases.iter().zip(&ty.cases) {
                    if name.as_str() != case.name {
                        bail!("mismatched case order");
                    }
                    match (&ty.ty, &case.ty) {
                        (Some(a), Some(b)) => self.valtype(a, b)?,
                        (None, None) => {}
                        _ => bail!("disagreement on case type"),
                    }
                }
                Ok(())
            }

            ComponentDefinedType::Future { ty: payload, .. } => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Future(p) => p,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a future"),
                };
                match (payload, ty) {
                    (Some(a), Some(b)) => self.valtype(a, b),
                    (None, None) => Ok(()),
                    _ => bail!("disagreement on future payload"),
                }
            }

            ComponentDefinedType::Stream { ty: payload, .. } => {
                let ty = match &self.resolve.types[id].kind {
                    TypeDefKind::Stream(p) => p,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a stream"),
                };
                match (payload, ty) {
                    (Some(a), Some(b)) => self.valtype(a, b),
                    (None, None) => Ok(()),
                    _ => bail!("disagreement on stream payload"),
                }
            }

            // A handle has to be for the same resource in both uses.
            ComponentDefinedType::Own(r) | ComponentDefinedType::Borrow(r) => {
                let wit = match &self.resolve.types[id].kind {
                    TypeDefKind::Handle(Handle::Own(t) | Handle::Borrow(t)) => *t,
                    TypeDefKind::Type(Type::Id(_)) => return Ok(()),
                    _ => bail!("expected a handle"),
                };
                let wasm = find_alias(self.types, self.type_map, ComponentAnyTypeId::from(*r));
                match wasm {
                    Some(wasm) if wasm != wit => bail!(
                        "cannot represent this component in WIT: uses of an interface disagree \
                         on which resource a handle is for"
                    ),
                    _ => Ok(()),
                }
            }

            // These have no recursive structure so they can bail out.
            ComponentDefinedType::Flags(_) | ComponentDefinedType::Enum(_) => Ok(()),
        }
    }

    fn valtype(&mut self, wasm: &ComponentValType, wit: &Type) -> Result<()> {
        let wasm = match wasm {
            ComponentValType::Type(wasm) => *wasm,
            ComponentValType::Primitive(_wasm) => {
                if let Type::Id(_) = wit {
                    bail!(
                        "cannot represent this component in WIT: a type is primitive here but \
                         not in another use of its interface"
                    );
                }
                return Ok(());
            }
        };
        let wit = match wit {
            Type::Id(id) => *id,
            _ => bail!("expected id-based type"),
        };
        let prev = match self.type_map.insert(wasm.into(), wit) {
            Some(prev) => prev,
            None => {
                let wasm = &self.types[wasm];
                return self.defined(wit, wasm);
            }
        };
        // If `wit` matches `prev` then we've just rediscovered what we already
        // knew which is that the `wasm` id maps to the `wit` id.
        //
        // If, however, `wit` is not equal to `prev` then that's more
        // interesting. Consider a component such as:
        //
        // ```wasm
        // (component
        //   (import (interface "a:b/name") (instance
        //      (type $l (list string))
        //      (type $foo (variant (case "l" $l)))
        //      (export "foo" (type (eq $foo)))
        //   ))
        //   (component $c
        //     (type $l (list string))
        //     (type $bar (variant (case "n" u16) (case "l" $l)))
        //     (export "bar" (type $bar))
        //     (type $foo (variant (case "l" $l)))
        //     (export "foo" (type $foo))
        //   )
        //   (instance $i (instantiate $c))
        //   (export (interface "a:b/name") (instance $i))
        // )
        // ```
        //
        // This roughly corresponds to:
        //
        // ```wit
        // package a:b
        //
        // interface name {
        //   variant bar {
        //     n(u16),
        //     l(list<string>),
        //   }
        //
        //   variant foo {
        //     l(list<string>),
        //   }
        // }
        //
        // world module {
        //   import name
        //   export name
        // }
        // ```
        //
        // In this situation first we'll see the `import` which records type
        // information for the `foo` type in `interface name`. Later on the full
        // picture of `interface name` becomes apparent with the export of a
        // component which has full type information. When walking over this
        // first `bar` is seen and its recursive structure.
        //
        // The problem arises when walking over the `foo` type. In this
        // situation the code path we're currently on will be hit because
        // there's a preexisting definition of `foo` from the import and it's
        // now going to be unified with what we've seen in the export. When
        // visiting the `list<string>` case of the `foo` variant this ends up
        // being different than the `list<string>` used by the `bar` variant. The
        // reason for this is that when visiting `bar` the wasm-defined `(list
        // string)` hasn't been seen before so a new type is allocated. Later
        // though this same wasm type is unified with the first `(list string)`
        // type in the `import`.
        //
        // All-in-all this ends up meaning that it's possible for `prev` to not
        // match `wit`. In this situation it means the decoded WIT interface
        // will have duplicate definitions of `list<string>`. This is,
        // theoretically, not that big of a problem because the same underlying
        // definition is still there and the meaning of the type is the same.
        // This can, however, perhaps be a problem for consumers where it's
        // assumed that all `list<string>` are equal and there's only one. For
        // example a bindings generator for C may assume that `list<string>`
        // will only appear once and generate a single name for it, but with two
        // different types in play here it may generate two types of the same
        // name (or something like that).
        //
        // For now though this is left for a future refactoring. Fixing this
        // issue would require tracking anonymous types during type translation
        // so the decoding process for the `bar` export would reuse the
        // `list<string>` type created from decoding the `foo` import. That's
        // somewhat nontrivial at this time, so it's left for a future
        // refactoring.
        let _ = prev;
        Ok(())
    }
}

pub(crate) trait InterfaceNameExt {
    fn to_package_name(&self, item: &ComponentItem) -> Result<PackageName>;
}

impl InterfaceNameExt for wasmparser::names::InterfaceName<'_> {
    fn to_package_name(&self, item: &ComponentItem) -> Result<PackageName> {
        Ok(PackageName {
            namespace: self.namespace().to_string(),
            name: self.package().to_string(),
            version: self.version(item.version_suffix.as_deref())?,
        })
    }
}

/// Whether `name` is a fully-qualified `namespace:package/name` rather than a
/// plain kebab name.
fn is_qualified_name(name: &str) -> bool {
    matches!(
        crate::parse_component_name(name)
            .map(|n| matches!(n.kind(), ComponentNameKind::Interface(_))),
        Ok(true)
    )
}
