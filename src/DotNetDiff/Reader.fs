namespace DotNetDiff

open System
open System.Globalization
open System.IO
open System.Linq
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Security.Cryptography
open Mono.Cecil

module Reader =
  type LoadResult =
    { Assemblies: AssemblyModel list
      Errors: string list }

  type private AssemblyCandidateKind =
    | ManagedAssembly
    | NotManagedAssembly
    | CandidateError of string

  let private normalizeName (value: string) =
    if String.IsNullOrWhiteSpace value then value else value.Replace("/", "+")

  let rec private formatTypeReference (typeReference: TypeReference) =
    match typeReference with
    | null ->
        String.Empty
    | :? RequiredModifierType as modifierType ->
        $"{formatTypeReference modifierType.ElementType} modreq({formatTypeReference modifierType.ModifierType})"
    | :? OptionalModifierType as modifierType ->
        $"{formatTypeReference modifierType.ElementType} modopt({formatTypeReference modifierType.ModifierType})"
    | :? ByReferenceType as byReferenceType ->
        $"{formatTypeReference byReferenceType.ElementType}&"
    | :? PointerType as pointerType ->
        $"{formatTypeReference pointerType.ElementType}*"
    | :? PinnedType as pinnedType ->
        $"{formatTypeReference pinnedType.ElementType} pinned"
    | :? ArrayType as arrayType ->
        let suffix =
          if arrayType.Rank <= 1 then
            "[]"
          else
            "[" + String.replicate (arrayType.Rank - 1) "," + "]"

        $"{formatTypeReference arrayType.ElementType}{suffix}"
    | :? GenericInstanceType as genericInstanceType ->
        let arguments =
          genericInstanceType.GenericArguments
          |> Seq.map formatTypeReference
          |> String.concat ", "

        $"{normalizeName genericInstanceType.ElementType.FullName}<{arguments}>"
    | :? GenericParameter as genericParameter ->
        genericParameter.Name
    | _ ->
        normalizeName typeReference.FullName

  let private normalizeRelativePath (rootPath: string) (assemblyPath: string) =
    if File.Exists rootPath then
      Path.GetFileName assemblyPath
    else
      Path.GetRelativePath(rootPath, assemblyPath).Replace('\\', '/')

  let private hasDosHeader (stream: Stream) =
    if stream.Length < 2L then
      false
    else
      let firstByte = stream.ReadByte()
      let secondByte = stream.ReadByte()
      stream.Position <- 0L
      firstByte = int 'M' && secondByte = int 'Z'

  let private classifyAssemblyCandidate (path: string) =
    try
      use stream = File.OpenRead path
      let hasMzHeader = hasDosHeader stream

      try
        use peReader = new PEReader(stream)

        if not peReader.HasMetadata then
          NotManagedAssembly
        else
          try
            if peReader.GetMetadataReader().IsAssembly then
              ManagedAssembly
            else
              NotManagedAssembly
          with error ->
            CandidateError error.Message
      with
      | :? BadImageFormatException as error ->
          if hasMzHeader then
            CandidateError error.Message
          else
            NotManagedAssembly
      | error ->
          CandidateError error.Message
    with error ->
      CandidateError error.Message

  let private candidateAssemblyPaths (path: string) =
    let fullPath = Path.GetFullPath path

    if File.Exists fullPath then
      [ fullPath ]
    elif Directory.Exists fullPath then
      Directory.EnumerateFiles(fullPath, "*.*", SearchOption.AllDirectories)
      |> Seq.filter (fun filePath ->
        let extension = Path.GetExtension(filePath)
        extension.Equals(".dll", StringComparison.OrdinalIgnoreCase)
        || extension.Equals(".exe", StringComparison.OrdinalIgnoreCase))
      |> Seq.map Path.GetFullPath
      |> Seq.sortWith (fun left right -> StringComparer.Ordinal.Compare(left, right))
      |> Seq.toList
    else
      invalidArg "path" $"Path does not exist: {path}"

  let private resolverSearchDirectories (rootPath: string) (candidates: string list) =
    seq {
      if File.Exists rootPath then
        let directory = Path.GetDirectoryName(Path.GetFullPath rootPath)

        if String.IsNullOrWhiteSpace directory |> not then
          yield directory
      else
        yield Path.GetFullPath rootPath

      for candidate in candidates do
        let directory = Path.GetDirectoryName candidate

        if String.IsNullOrWhiteSpace directory |> not then
          yield directory
    }
    |> Seq.distinct
    |> Seq.sortWith (fun left right -> StringComparer.Ordinal.Compare(left, right))
    |> Seq.toList

  let private hashStream (stream: Stream) =
    use sha = SHA256.Create()
    let hash = sha.ComputeHash stream
    Convert.ToHexString(hash).ToLowerInvariant()

  let private sortedDistinct values =
    values |> Seq.filter (String.IsNullOrWhiteSpace >> not) |> Seq.distinct |> Seq.sort |> Seq.toList

  let private shouldTrackAttribute (attributeName: string) =
    let ignoredPrefixes =
      [ "System.Runtime.CompilerServices.NullablePublicOnlyAttribute"
        "System.Runtime.CompilerServices.NullableAttribute"
        "System.Runtime.CompilerServices.NullableContextAttribute"
        "System.Runtime.CompilerServices.RefSafetyRulesAttribute"
        "System.Runtime.CompilerServices.CompilerGeneratedAttribute"
        "System.Runtime.CompilerServices.IsByRefLikeAttribute"
        "System.Runtime.CompilerServices.IsReadOnlyAttribute"
        "System.Runtime.CompilerServices.CompilerFeatureRequiredAttribute"
        "System.Runtime.CompilerServices.ExtensionAttribute"
        "System.Diagnostics.Debugger"
        "System.Runtime.Versioning.TargetFrameworkAttribute"
        "System.Runtime.Versioning.NonVersionableAttribute"
        "System.Reflection.AssemblyCompanyAttribute"
        "System.Reflection.AssemblyConfigurationAttribute"
        "System.Reflection.AssemblyCopyrightAttribute"
        "System.Reflection.AssemblyDescriptionAttribute"
        "System.Reflection.AssemblyFileVersionAttribute"
        "System.Reflection.AssemblyInformationalVersionAttribute"
        "System.Reflection.AssemblyProductAttribute"
        "System.Reflection.AssemblyTitleAttribute"
        "System.Reflection.AssemblyVersionAttribute" ]

    ignoredPrefixes
    |> List.exists (fun prefix -> attributeName.StartsWith(prefix, StringComparison.Ordinal))
    |> not

  let rec private formatAttributeValue (value: obj) =
    match value with
    | null -> "null"
    | :? CustomAttributeArgument as argument -> formatAttributeValue argument.Value
    | :? (CustomAttributeArgument[]) as arguments ->
        arguments
        |> Seq.map (fun argument -> formatAttributeValue argument.Value)
        |> String.concat ", "
        |> fun text -> $"[{text}]"
    | :? TypeReference as typeReference -> $"typeof({formatTypeReference typeReference})"
    | :? string as text -> $"\"{text}\""
    | :? char as character -> $"'{character}'"
    | :? bool as flag -> if flag then "true" else "false"
    | :? float32 as number -> number.ToString("R", CultureInfo.InvariantCulture) + "f"
    | :? float as number -> number.ToString("R", CultureInfo.InvariantCulture)
    | :? decimal as number -> $"{number.ToString(CultureInfo.InvariantCulture)}m"
    | :? IFormattable as formattable -> formattable.ToString(null, CultureInfo.InvariantCulture)
    | _ -> string value

  let private formatCustomAttributeDescriptor (attribute: CustomAttribute) =
    let typeName = normalizeName attribute.AttributeType.FullName

    let ctorArgs =
      attribute.ConstructorArguments
      |> Seq.map (fun argument -> formatAttributeValue argument.Value)
      |> Seq.toList

    let fieldArgs =
      attribute.Fields
      |> Seq.map (fun field -> $"{field.Name}={formatAttributeValue field.Argument.Value}")
      |> Seq.toList

    let propertyArgs =
      attribute.Properties
      |> Seq.map (fun property -> $"{property.Name}={formatAttributeValue property.Argument.Value}")
      |> Seq.toList

    let allArgs = ctorArgs @ fieldArgs @ propertyArgs

    if allArgs.IsEmpty then
      typeName
    else
      let argumentText = String.concat ", " allArgs
      $"{typeName}({argumentText})"

  let private attributeNames (attributes: seq<CustomAttribute>) =
    attributes
    |> Seq.filter (fun attribute -> shouldTrackAttribute (normalizeName attribute.AttributeType.FullName))
    |> Seq.map formatCustomAttributeDescriptor
    |> sortedDistinct

  let private hasAttribute fullName (attributes: seq<CustomAttribute>) =
    attributes
    |> Seq.exists (fun attribute ->
      String.Equals(normalizeName attribute.AttributeType.FullName, fullName, StringComparison.Ordinal))

  type private NullabilityFormatState =
    { RemainingFlags: int list
      FallbackContext: int option }

  let rec private tryReadNullableFlagValue (value: obj) =
    match value with
    | null -> None
    | :? byte as number -> Some(int number)
    | :? sbyte as number -> Some(int number)
    | :? int16 as number -> Some(int number)
    | :? uint16 as number -> Some(int number)
    | :? int32 as number -> Some number
    | :? uint32 as number -> Some(int number)
    | :? CustomAttributeArgument as argument -> tryReadNullableFlagValue argument.Value
    | _ -> None

  let private nullableFlagsFromAttributes (attributes: seq<CustomAttribute>) =
    attributes
    |> Seq.tryPick (fun attribute ->
      if String.Equals(
        normalizeName attribute.AttributeType.FullName,
        "System.Runtime.CompilerServices.NullableAttribute",
        StringComparison.Ordinal
      ) then
        attribute.ConstructorArguments
        |> Seq.tryHead
        |> Option.bind (fun argument ->
          match argument.Value with
          | :? (CustomAttributeArgument[]) as values ->
              values |> Array.choose (fun value -> tryReadNullableFlagValue value.Value) |> Array.toList |> Some
          | _ -> tryReadNullableFlagValue argument.Value |> Option.map List.singleton)
      else
        None)

  let private nullableContextFromAttributes (attributes: seq<CustomAttribute>) =
    attributes
    |> Seq.tryPick (fun attribute ->
      if String.Equals(
        normalizeName attribute.AttributeType.FullName,
        "System.Runtime.CompilerServices.NullableContextAttribute",
        StringComparison.Ordinal
      ) then
        attribute.ConstructorArguments |> Seq.tryHead |> Option.bind (fun argument -> tryReadNullableFlagValue argument.Value)
      else
        None)

  let rec private nullableContextForTypeDefinition (typeDef: TypeDefinition) =
    nullableContextFromAttributes typeDef.CustomAttributes
    |> Option.orElseWith (fun () ->
      typeDef.DeclaringType |> Option.ofObj |> Option.bind nullableContextForTypeDefinition)
    |> Option.orElseWith (fun () -> nullableContextFromAttributes typeDef.Module.CustomAttributes)
    |> Option.orElseWith (fun () -> nullableContextFromAttributes typeDef.Module.Assembly.CustomAttributes)

  let private nullableContextForMethod (methodDef: MethodDefinition) =
    nullableContextFromAttributes methodDef.CustomAttributes
    |> Option.orElseWith (fun () -> nullableContextForTypeDefinition methodDef.DeclaringType)

  let private nullableContextForField (fieldDef: FieldDefinition) =
    nullableContextFromAttributes fieldDef.CustomAttributes
    |> Option.orElseWith (fun () -> nullableContextForTypeDefinition fieldDef.DeclaringType)

  let private nullableContextForProperty (propertyDef: PropertyDefinition) =
    nullableContextFromAttributes propertyDef.CustomAttributes
    |> Option.orElseWith (fun () -> nullableContextForTypeDefinition propertyDef.DeclaringType)

  let private nullableContextForEvent (eventDef: EventDefinition) =
    nullableContextFromAttributes eventDef.CustomAttributes
    |> Option.orElseWith (fun () -> nullableContextForTypeDefinition eventDef.DeclaringType)

  let private nullableContextForGenericParameter (genericParameter: GenericParameter) =
    nullableContextFromAttributes genericParameter.CustomAttributes
    |> Option.orElseWith (fun () ->
      match genericParameter.Owner with
      | :? MethodDefinition as methodDef -> nullableContextForMethod methodDef
      | :? TypeDefinition as typeDef -> nullableContextForTypeDefinition typeDef
      | _ -> None)

  let private shouldConsumeNullabilityFlag (typeReference: TypeReference) =
    match typeReference with
    | null -> false
    | :? ArrayType -> true
    | :? GenericParameter -> true
    | :? GenericInstanceType as genericInstanceType -> not genericInstanceType.IsValueType
    | :? ByReferenceType -> false
    | :? PointerType -> false
    | :? PinnedType -> false
    | :? RequiredModifierType -> false
    | :? OptionalModifierType -> false
    | _ -> not typeReference.IsValueType

  let private consumeNullabilityFlag (typeReference: TypeReference) (state: NullabilityFormatState) =
    if shouldConsumeNullabilityFlag typeReference then
      match state.RemainingFlags with
      | nextFlag :: remainingFlags ->
          Some nextFlag, { state with RemainingFlags = remainingFlags }
      | [] ->
          state.FallbackContext, state
    else
      None, state

  let private appendNullabilitySuffix nullableFlag renderedType =
    if nullableFlag = Some 2 then
      renderedType + "?"
    else
      renderedType

  let private isSelfTypeReference selfTypeFullName (typeReference: TypeReference) =
    match selfTypeFullName, typeReference with
    | Some expectedFullName, null ->
        false
    | Some expectedFullName, _ ->
        String.Equals(normalizeName typeReference.FullName, expectedFullName, StringComparison.Ordinal)
    | None, _ ->
        false

  let rec private formatTypeReferenceCore selfTypeFullName (state: NullabilityFormatState) (typeReference: TypeReference) =
    match typeReference with
    | null ->
        String.Empty, state
    | :? RequiredModifierType as modifierType ->
        let renderedElement, nextState = formatTypeReferenceCore selfTypeFullName state modifierType.ElementType
        $"{renderedElement} modreq({formatTypeReference modifierType.ModifierType})", nextState
    | :? OptionalModifierType as modifierType ->
        let renderedElement, nextState = formatTypeReferenceCore selfTypeFullName state modifierType.ElementType
        $"{renderedElement} modopt({formatTypeReference modifierType.ModifierType})", nextState
    | :? ByReferenceType as byReferenceType ->
        let renderedElement, nextState = formatTypeReferenceCore selfTypeFullName state byReferenceType.ElementType
        $"{renderedElement}&", nextState
    | :? PointerType as pointerType ->
        let renderedElement, nextState = formatTypeReferenceCore selfTypeFullName state pointerType.ElementType
        $"{renderedElement}*", nextState
    | :? PinnedType as pinnedType ->
        let renderedElement, nextState = formatTypeReferenceCore selfTypeFullName state pinnedType.ElementType
        $"{renderedElement} pinned", nextState
    | :? ArrayType as arrayType ->
        let nullableFlag, stateAfterArray = consumeNullabilityFlag typeReference state

        let suffix =
          if arrayType.Rank <= 1 then
            "[]"
          else
            "[" + String.replicate (arrayType.Rank - 1) "," + "]"

        let renderedElement, nextState = formatTypeReferenceCore selfTypeFullName stateAfterArray arrayType.ElementType
        appendNullabilitySuffix nullableFlag $"{renderedElement}{suffix}", nextState
    | :? GenericInstanceType as genericInstanceType when
        String.Equals(genericInstanceType.ElementType.FullName, "System.Nullable`1", StringComparison.Ordinal)
        && genericInstanceType.GenericArguments.Count = 1 ->
        let renderedArgument, nextState =
          formatTypeReferenceCore selfTypeFullName state genericInstanceType.GenericArguments[0]

        renderedArgument + "?", nextState
    | :? GenericInstanceType as genericInstanceType ->
        let nullableFlag, stateAfterInstance = consumeNullabilityFlag typeReference state

        let renderedArguments, nextState =
          (([], stateAfterInstance), genericInstanceType.GenericArguments)
          ||> Seq.fold (fun (acc, currentState) argument ->
            let renderedArgument, updatedState = formatTypeReferenceCore selfTypeFullName currentState argument
            acc @ [ renderedArgument ], updatedState)

        let argumentText = String.concat ", " renderedArguments
        let elementTypeName =
          if isSelfTypeReference selfTypeFullName genericInstanceType.ElementType then
            "__SELF__"
          else
            normalizeName genericInstanceType.ElementType.FullName

        let coreType = $"{elementTypeName}<{argumentText}>"
        appendNullabilitySuffix nullableFlag coreType, nextState
    | :? GenericParameter as genericParameter ->
        let nullableFlag, nextState = consumeNullabilityFlag typeReference state
        appendNullabilitySuffix nullableFlag genericParameter.Name, nextState
    | _ ->
        let nullableFlag, nextState = consumeNullabilityFlag typeReference state
        let renderedType =
          if isSelfTypeReference selfTypeFullName typeReference then
            "__SELF__"
          else
            normalizeName typeReference.FullName

        appendNullabilitySuffix nullableFlag renderedType, nextState

  let private formatTypeReferenceWithNullability
    (typeReference: TypeReference)
    (nullableFlags: int list option)
    (nullableContext: int option)
    =
    formatTypeReferenceCore
      None
      { RemainingFlags = nullableFlags |> Option.defaultValue []
        FallbackContext = nullableContext }
      typeReference
    |> fst

  let private formatTypeReferenceShapeWithNullability
    (declaringTypeFullName: string)
    (typeReference: TypeReference)
    (nullableFlags: int list option)
    (nullableContext: int option)
    =
    formatTypeReferenceCore
      (Some declaringTypeFullName)
      { RemainingFlags = nullableFlags |> Option.defaultValue []
        FallbackContext = nullableContext }
      typeReference
    |> fst

  let private normalizeTypeReferenceName
    (typeReference: TypeReference)
    (nullableFlags: int list option)
    (nullableContext: int option)
    =
    formatTypeReferenceWithNullability typeReference nullableFlags nullableContext

  let private normalizeTypeReferenceShapeName
    (declaringTypeFullName: string)
    (typeReference: TypeReference)
    (nullableFlags: int list option)
    (nullableContext: int option)
    =
    formatTypeReferenceShapeWithNullability declaringTypeFullName typeReference nullableFlags nullableContext

  let private typeVisibility (typeDef: TypeDefinition) =
    if typeDef.IsPublic || typeDef.IsNestedPublic then
      "public"
    elif typeDef.IsNestedFamily then
      "protected"
    elif typeDef.IsNestedFamilyOrAssembly then
      "protected_internal"
    elif typeDef.IsNestedFamilyAndAssembly then
      "private_protected"
    elif typeDef.IsNotPublic || typeDef.IsNestedAssembly then
      "internal"
    elif typeDef.IsNestedPrivate then
      "private"
    else
      "other"

  let private methodVisibility (methodDef: MethodDefinition) =
    if methodDef.IsPublic then
      "public"
    elif methodDef.IsFamily then
      "protected"
    elif methodDef.IsFamilyOrAssembly then
      "protected_internal"
    elif methodDef.IsFamilyAndAssembly then
      "private_protected"
    elif methodDef.IsAssembly then
      "internal"
    elif methodDef.IsPrivate then
      "private"
    else
      "other"

  let private fieldVisibility (fieldDef: FieldDefinition) =
    if fieldDef.IsPublic then
      "public"
    elif fieldDef.IsFamily then
      "protected"
    elif fieldDef.IsFamilyOrAssembly then
      "protected_internal"
    elif fieldDef.IsFamilyAndAssembly then
      "private_protected"
    elif fieldDef.IsAssembly then
      "internal"
    elif fieldDef.IsPrivate then
      "private"
    else
      "other"

  let private visibilityRank visibility =
    match visibility with
    | "public" -> 6
    | "protected_internal" -> 5
    | "protected" -> 4
    | "private_protected" -> 3
    | "internal" -> 2
    | "private" -> 1
    | _ -> 0

  let private visibleOutsideAssembly visibility =
    visibility = "public" || visibility = "protected" || visibility = "protected_internal"

  let rec private effectiveTypeVisibleOutsideAssembly (typeDef: TypeDefinition) =
    let currentVisibility = typeVisibility typeDef

    if not (visibleOutsideAssembly currentVisibility) then
      false
    else
      match typeDef.DeclaringType |> Option.ofObj with
      | Some declaringType -> effectiveTypeVisibleOutsideAssembly declaringType
      | None -> true

  let private propertyVisibility (propertyDef: PropertyDefinition) =
    [ propertyDef.GetMethod; propertyDef.SetMethod ]
    |> List.choose Option.ofObj
    |> List.map methodVisibility
    |> List.sortByDescending visibilityRank
    |> List.tryHead
    |> Option.defaultValue "private"

  let private eventVisibility (eventDef: EventDefinition) =
    [ eventDef.AddMethod; eventDef.RemoveMethod; eventDef.InvokeMethod ]
    |> List.choose Option.ofObj
    |> List.map methodVisibility
    |> List.sortByDescending visibilityRank
    |> List.tryHead
    |> Option.defaultValue "private"

  let private shouldIncludeType publicOnly (typeDef: TypeDefinition) =
    typeDef.Name <> "<Module>"
    && not (typeDef.Name.StartsWith("<", StringComparison.Ordinal))
    && not (hasAttribute "System.Runtime.CompilerServices.CompilerGeneratedAttribute" typeDef.CustomAttributes)
    && (not publicOnly || effectiveTypeVisibleOutsideAssembly typeDef)

  let private shouldIncludeMethod publicOnly (methodDef: MethodDefinition) =
    let visibility = methodVisibility methodDef

    not methodDef.IsGetter
    && not methodDef.IsSetter
    && not methodDef.IsAddOn
    && not methodDef.IsRemoveOn
    && not methodDef.IsFire
    && not methodDef.IsCompilerControlled
    && not (methodDef.Name.StartsWith("<", StringComparison.Ordinal))
    && not (hasAttribute "System.Runtime.CompilerServices.CompilerGeneratedAttribute" methodDef.CustomAttributes)
    && (not publicOnly || visibleOutsideAssembly visibility)

  let private shouldIncludeField publicOnly (fieldDef: FieldDefinition) =
    let visibility = fieldVisibility fieldDef

    not fieldDef.IsSpecialName
    && not (fieldDef.Name.StartsWith("<", StringComparison.Ordinal))
    && not (hasAttribute "System.Runtime.CompilerServices.CompilerGeneratedAttribute" fieldDef.CustomAttributes)
    && (not publicOnly || visibleOutsideAssembly visibility)

  let private shouldIncludeProperty publicOnly (propertyDef: PropertyDefinition) =
    let visibility = propertyVisibility propertyDef
    (not publicOnly || visibleOutsideAssembly visibility)

  let private shouldIncludeEvent publicOnly (eventDef: EventDefinition) =
    let visibility = eventVisibility eventDef
    (not publicOnly || visibleOutsideAssembly visibility)

  let private typeKind (typeDef: TypeDefinition) =
    let baseName =
      typeDef.BaseType
      |> Option.ofObj
      |> Option.map (fun baseType ->
        normalizeTypeReferenceName
          baseType
          (nullableFlagsFromAttributes typeDef.CustomAttributes)
          (nullableContextForTypeDefinition typeDef))

    if typeDef.IsInterface then
      "interface"
    elif typeDef.IsEnum then
      "enum"
    elif typeDef.IsValueType then
      "struct"
    elif baseName = Some "System.MulticastDelegate" || baseName = Some "System.Delegate" then
      "delegate"
    else
      "class"

  let private enumUnderlyingType (typeDef: TypeDefinition) =
    if typeDef.IsEnum then
      typeDef.Fields
      |> Seq.tryFind (fun fieldDef -> String.Equals(fieldDef.Name, "value__", StringComparison.Ordinal))
      |> Option.map (fun fieldDef -> normalizeTypeReferenceName fieldDef.FieldType None None)
    else
      None

  let private parameterNullableContext ownerNullableContext (parameter: ParameterDefinition) =
    nullableContextFromAttributes parameter.CustomAttributes |> Option.orElse ownerNullableContext

  let private parameterTypeName ownerNullableContext (parameter: ParameterDefinition) =
    normalizeTypeReferenceName
      parameter.ParameterType
      (nullableFlagsFromAttributes parameter.CustomAttributes)
      (parameterNullableContext ownerNullableContext parameter)

  let private parameterTypes ownerNullableContext (parameters: seq<ParameterDefinition>) =
    parameters |> Seq.map (parameterTypeName ownerNullableContext) |> Seq.toList

  let private parameterValueType ownerNullableContext (parameter: ParameterDefinition) =
    let nullableFlags = nullableFlagsFromAttributes parameter.CustomAttributes
    let nullableContext = parameterNullableContext ownerNullableContext parameter

    match parameter.ParameterType with
    | :? ByReferenceType as byReferenceType ->
        normalizeTypeReferenceName byReferenceType.ElementType nullableFlags nullableContext
    | _ ->
        normalizeTypeReferenceName parameter.ParameterType nullableFlags nullableContext

  let private parameterShapeValueType declaringTypeFullName ownerNullableContext (parameter: ParameterDefinition) =
    let nullableFlags = nullableFlagsFromAttributes parameter.CustomAttributes
    let nullableContext = parameterNullableContext ownerNullableContext parameter

    match parameter.ParameterType with
    | :? ByReferenceType as byReferenceType ->
        normalizeTypeReferenceShapeName declaringTypeFullName byReferenceType.ElementType nullableFlags nullableContext
    | _ ->
        normalizeTypeReferenceShapeName declaringTypeFullName parameter.ParameterType nullableFlags nullableContext

  let private formatConstantValue (value: obj) =
    match value with
    | null -> "null"
    | :? string as text -> $"\"{text}\""
    | :? char as character -> $"'{character}'"
    | :? bool as flag -> if flag then "true" else "false"
    | :? float32 as number -> number.ToString("R", CultureInfo.InvariantCulture) + "f"
    | :? float as number -> number.ToString("R", CultureInfo.InvariantCulture)
    | :? decimal as number -> $"{number.ToString(CultureInfo.InvariantCulture)}m"
    | :? IFormattable as formattable -> formattable.ToString(null, CultureInfo.InvariantCulture)
    | _ -> string value

  let private parameterDescriptorFromBaseType baseType (parameter: ParameterDefinition) =
    let head =
      match parameter.ParameterType with
      | :? ByReferenceType ->
          let modifier =
            if parameter.IsOut then
              "out"
            elif parameter.IsIn then
              "in"
            else
              "ref"

          $"{modifier} {baseType}"
      | _ ->
          baseType

    let metadata =
      [ if parameter.IsOptional then
          "optional"

        if parameter.HasConstant then
          $"default={formatConstantValue parameter.Constant}" ]

    if metadata.IsEmpty then
      head
    else
      let metadataText = String.concat "; " metadata
      $"{head} ({metadataText})"

  let private parameterDescriptor ownerNullableContext (parameter: ParameterDefinition) =
    parameterDescriptorFromBaseType (parameterValueType ownerNullableContext parameter) parameter

  let private parameterShapeDescriptor declaringTypeFullName ownerNullableContext (parameter: ParameterDefinition) =
    parameterDescriptorFromBaseType (parameterShapeValueType declaringTypeFullName ownerNullableContext parameter) parameter

  let private genericParameterDescriptor (genericParameter: GenericParameter) =
    let nullableContext = nullableContextForGenericParameter genericParameter
    let genericParameterName =
      normalizeTypeReferenceName
        genericParameter
        (nullableFlagsFromAttributes genericParameter.CustomAttributes)
        nullableContext

    let variance =
      if genericParameter.IsContravariant then
        Some "variance=in"
      elif genericParameter.IsCovariant then
        Some "variance=out"
      else
        None

    let constraints =
      [ if genericParameter.HasReferenceTypeConstraint then
          "class"

        if genericParameter.HasNotNullableValueTypeConstraint then
          "struct"

        if genericParameter.HasDefaultConstructorConstraint then
          "new()"

        for constraintDef in genericParameter.Constraints do
          normalizeTypeReferenceName constraintDef.ConstraintType None nullableContext ]

    let attributes = attributeNames genericParameter.CustomAttributes

    let parts =
      let constraintText =
        if constraints.IsEmpty then
          None
        else
          Some(String.concat "; " constraints)

      let attributeText =
        if attributes.IsEmpty then
          None
        else
          Some(String.concat "; " attributes)

      [ Some genericParameterName
        variance
        constraintText |> Option.map (fun text -> $"constraints=[{text}]")
        attributeText |> Option.map (fun text -> $"attributes=[{text}]") ]
      |> List.choose id

    String.concat " " parts

  let private parameterNames (parameters: seq<ParameterDefinition>) =
    parameters |> Seq.map (fun parameter -> parameter.Name) |> Seq.toList

  let private parameterAttributeDescriptors (parameters: seq<ParameterDefinition>) =
    parameters |> Seq.map (fun parameter -> attributeNames parameter.CustomAttributes) |> Seq.toList

  let private parameterContract ownerNullableContext (parameter: ParameterDefinition) =
    let baseDescriptor =
      let descriptor = parameterDescriptor ownerNullableContext parameter

      if String.IsNullOrWhiteSpace parameter.Name then
        descriptor
      else
        $"{parameter.Name}: {descriptor}"

    let attributes = attributeNames parameter.CustomAttributes

    if attributes.IsEmpty then
      baseDescriptor
    else
      let attributeText = String.concat "; " attributes
      $"{baseDescriptor} [{attributeText}]"

  let private parameterContracts ownerNullableContext (parameters: seq<ParameterDefinition>) =
    parameters |> Seq.map (parameterContract ownerNullableContext) |> Seq.toList

  let private returnAttributeDescriptors (methodDef: MethodDefinition) =
    attributeNames methodDef.MethodReturnType.CustomAttributes

  let private returnContract (methodDef: MethodDefinition) =
    let returnType =
      normalizeTypeReferenceName
        methodDef.ReturnType
        (nullableFlagsFromAttributes methodDef.MethodReturnType.CustomAttributes)
        (nullableContextFromAttributes methodDef.MethodReturnType.CustomAttributes
         |> Option.orElseWith (fun () -> nullableContextForMethod methodDef))

    let attributes = returnAttributeDescriptors methodDef

    if attributes.IsEmpty then
      returnType
    else
      let attributeText = String.concat "; " attributes
      $"{returnType} [{attributeText}]"

  let private accessorContract accessorName (methodDef: MethodDefinition) =
    let parameters = methodDef.Parameters |> parameterContracts (nullableContextForMethod methodDef) |> String.concat ", "
    $"{accessorName}({parameters}): {returnContract methodDef}"

  let private formatGenericSuffix genericArity =
    if genericArity > 0 then $"`{genericArity}" else String.Empty

  let private buildMethodModel (declaringType: TypeModel) (methodDef: MethodDefinition) =
    let methodNullableContext = nullableContextForMethod methodDef
    let parameterTypeNames = parameterTypes methodNullableContext methodDef.Parameters
    let parameterDescriptors = methodDef.Parameters |> Seq.map (parameterDescriptor methodNullableContext) |> Seq.toList
    let selfShapeParams =
      methodDef.Parameters
      |> Seq.map (parameterShapeDescriptor declaringType.FullName methodNullableContext)
      |> Seq.toList
    let parameterNameList = parameterNames methodDef.Parameters
    let parameterAttributeList = parameterAttributeDescriptors methodDef.Parameters
    let genericParameterDescriptors = methodDef.GenericParameters |> Seq.map genericParameterDescriptor |> Seq.toList
    let returnShapeType =
      normalizeTypeReferenceShapeName
        declaringType.FullName
        methodDef.ReturnType
        (nullableFlagsFromAttributes methodDef.MethodReturnType.CustomAttributes)
        (nullableContextFromAttributes methodDef.MethodReturnType.CustomAttributes
         |> Option.orElse methodNullableContext)
    let returnType =
      normalizeTypeReferenceName
        methodDef.ReturnType
        (nullableFlagsFromAttributes methodDef.MethodReturnType.CustomAttributes)
        (nullableContextFromAttributes methodDef.MethodReturnType.CustomAttributes
         |> Option.orElse methodNullableContext)
    let methodReturnContract = returnContract methodDef
    let methodReturnAttributes = returnAttributeDescriptors methodDef
    let genericSuffix = formatGenericSuffix methodDef.GenericParameters.Count
    let joinedParameterTypes = String.concat ", " parameterDescriptors
    let joinedSelfShapeParams = String.concat ", " selfShapeParams

    let signature =
      $"{methodDef.Name}{genericSuffix}({joinedParameterTypes}): {returnType}"

    let signatureShape =
      $"({joinedSelfShapeParams}): {returnShapeType}{genericSuffix}"

    { Id = $"{declaringType.Id}::{methodDef.Name}|{signatureShape}"
      ExactKey = $"method|{methodDef.Name}|{signatureShape}"
      ShapeKey = $"method|{signatureShape}"
      Kind = "method"
      Name = methodDef.Name
      DisplayName = signature
      DeclaringTypeId = declaringType.Id
      DeclaringTypeName = declaringType.FullName
      Signature = signature
      SignatureShape = signatureShape
      ReturnType = Some returnType
      ParameterTypes = parameterTypeNames
      ParameterDescriptors = parameterDescriptors
      ParameterNames = parameterNameList
      ParameterAttributeDescriptors = parameterAttributeList
      GenericParameterDescriptors = genericParameterDescriptors
      GenericArity = methodDef.GenericParameters.Count
      ValueType = Some returnType
      ReturnDescriptor = Some methodReturnContract
      ReturnAttributeDescriptors = methodReturnAttributes
      Visibility = methodVisibility methodDef
      IsStatic = methodDef.IsStatic
      IsAbstract = methodDef.IsAbstract
      IsVirtual = methodDef.IsVirtual
      IsConst = false
      IsReadOnly = false
      ConstantValue = None
      IsExtensionMethod = hasAttribute "System.Runtime.CompilerServices.ExtensionAttribute" methodDef.CustomAttributes
      GetterVisibility = None
      SetterVisibility = None
      AdderVisibility = None
      RemoverVisibility = None
      InvokerVisibility = None
      GetterContract = None
      SetterContract = None
      AdderContract = None
      RemoverContract = None
      InvokerContract = None
      Attributes = attributeNames methodDef.CustomAttributes }

  let private buildPropertyModel (declaringType: TypeModel) (propertyDef: PropertyDefinition) =
    let propertyNullableContext = nullableContextForProperty propertyDef
    let parameterTypeNames = parameterTypes propertyNullableContext propertyDef.Parameters
    let parameterDescriptors = propertyDef.Parameters |> Seq.map (parameterDescriptor propertyNullableContext) |> Seq.toList
    let selfShapeParams =
      propertyDef.Parameters
      |> Seq.map (parameterShapeDescriptor declaringType.FullName propertyNullableContext)
      |> Seq.toList
    let parameterNameList = parameterNames propertyDef.Parameters
    let parameterAttributeList = parameterAttributeDescriptors propertyDef.Parameters
    let propertyType =
      normalizeTypeReferenceName
        propertyDef.PropertyType
        (nullableFlagsFromAttributes propertyDef.CustomAttributes)
        propertyNullableContext
    let selfShapeType =
      normalizeTypeReferenceShapeName
        declaringType.FullName
        propertyDef.PropertyType
        (nullableFlagsFromAttributes propertyDef.CustomAttributes)
        propertyNullableContext
    let joinedParameterTypes = String.concat ", " parameterDescriptors
    let joinedSelfShapeParams = String.concat ", " selfShapeParams

    let displayName =
      if parameterTypeNames.IsEmpty then
        $"{propertyDef.Name}: {propertyType}"
      else
        $"{propertyDef.Name}[{joinedParameterTypes}]: {propertyType}"

    let signatureShape =
      if parameterTypeNames.IsEmpty then
        selfShapeType
      else
        $"{selfShapeType}[{joinedSelfShapeParams}]"

    let accessor =
      propertyDef.GetMethod
      |> Option.ofObj
      |> Option.orElseWith (fun () -> propertyDef.SetMethod |> Option.ofObj)

    { Id = $"{declaringType.Id}::{propertyDef.Name}|{signatureShape}"
      ExactKey = $"property|{propertyDef.Name}|{signatureShape}"
      ShapeKey = $"property|{signatureShape}"
      Kind = "property"
      Name = propertyDef.Name
      DisplayName = displayName
      DeclaringTypeId = declaringType.Id
      DeclaringTypeName = declaringType.FullName
      Signature = displayName
      SignatureShape = signatureShape
      ReturnType = Some propertyType
      ParameterTypes = parameterTypeNames
      ParameterDescriptors = parameterDescriptors
      ParameterNames = parameterNameList
      ParameterAttributeDescriptors = parameterAttributeList
      GenericParameterDescriptors = []
      GenericArity = 0
      ValueType = Some propertyType
      ReturnDescriptor = None
      ReturnAttributeDescriptors = []
      Visibility = propertyVisibility propertyDef
      IsStatic = accessor |> Option.map (fun methodDef -> methodDef.IsStatic) |> Option.defaultValue false
      IsAbstract = accessor |> Option.map (fun methodDef -> methodDef.IsAbstract) |> Option.defaultValue false
      IsVirtual = accessor |> Option.map (fun methodDef -> methodDef.IsVirtual) |> Option.defaultValue false
      IsConst = false
      IsReadOnly = false
      ConstantValue = None
      IsExtensionMethod = false
      GetterVisibility = propertyDef.GetMethod |> Option.ofObj |> Option.map methodVisibility
      SetterVisibility = propertyDef.SetMethod |> Option.ofObj |> Option.map methodVisibility
      AdderVisibility = None
      RemoverVisibility = None
      InvokerVisibility = None
      GetterContract = propertyDef.GetMethod |> Option.ofObj |> Option.map (accessorContract "get")
      SetterContract = propertyDef.SetMethod |> Option.ofObj |> Option.map (accessorContract "set")
      AdderContract = None
      RemoverContract = None
      InvokerContract = None
      Attributes = attributeNames propertyDef.CustomAttributes }

  let private buildFieldModel (declaringType: TypeModel) (fieldDef: FieldDefinition) =
    let fieldType =
      normalizeTypeReferenceName
        fieldDef.FieldType
        (nullableFlagsFromAttributes fieldDef.CustomAttributes)
        (nullableContextForField fieldDef)
    let shapeType =
      normalizeTypeReferenceShapeName
        declaringType.FullName
        fieldDef.FieldType
        (nullableFlagsFromAttributes fieldDef.CustomAttributes)
        (nullableContextForField fieldDef)
    let displayName = $"{fieldDef.Name}: {fieldType}"

    { Id = $"{declaringType.Id}::{fieldDef.Name}|{shapeType}"
      ExactKey = $"field|{fieldDef.Name}|{shapeType}"
      ShapeKey = $"field|{shapeType}"
      Kind = "field"
      Name = fieldDef.Name
      DisplayName = displayName
      DeclaringTypeId = declaringType.Id
      DeclaringTypeName = declaringType.FullName
      Signature = displayName
      SignatureShape = shapeType
      ReturnType = Some fieldType
      ParameterTypes = []
      ParameterDescriptors = []
      ParameterNames = []
      ParameterAttributeDescriptors = []
      GenericParameterDescriptors = []
      GenericArity = 0
      ValueType = Some fieldType
      ReturnDescriptor = None
      ReturnAttributeDescriptors = []
      Visibility = fieldVisibility fieldDef
      IsStatic = fieldDef.IsStatic
      IsAbstract = false
      IsVirtual = false
      IsConst = fieldDef.IsLiteral
      IsReadOnly = fieldDef.IsInitOnly
      ConstantValue = if fieldDef.HasConstant then Some(formatConstantValue fieldDef.Constant) else None
      IsExtensionMethod = false
      GetterVisibility = None
      SetterVisibility = None
      AdderVisibility = None
      RemoverVisibility = None
      InvokerVisibility = None
      GetterContract = None
      SetterContract = None
      AdderContract = None
      RemoverContract = None
      InvokerContract = None
      Attributes = attributeNames fieldDef.CustomAttributes }

  let private buildEventModel (declaringType: TypeModel) (eventDef: EventDefinition) =
    let eventType =
      normalizeTypeReferenceName
        eventDef.EventType
        (nullableFlagsFromAttributes eventDef.CustomAttributes)
        (nullableContextForEvent eventDef)
    let shapeType =
      normalizeTypeReferenceShapeName
        declaringType.FullName
        eventDef.EventType
        (nullableFlagsFromAttributes eventDef.CustomAttributes)
        (nullableContextForEvent eventDef)
    let displayName = $"{eventDef.Name}: {eventType}"
    let accessor =
      eventDef.AddMethod
      |> Option.ofObj
      |> Option.orElseWith (fun () -> eventDef.RemoveMethod |> Option.ofObj)

    { Id = $"{declaringType.Id}::{eventDef.Name}|{shapeType}"
      ExactKey = $"event|{eventDef.Name}|{shapeType}"
      ShapeKey = $"event|{shapeType}"
      Kind = "event"
      Name = eventDef.Name
      DisplayName = displayName
      DeclaringTypeId = declaringType.Id
      DeclaringTypeName = declaringType.FullName
      Signature = displayName
      SignatureShape = shapeType
      ReturnType = Some eventType
      ParameterTypes = []
      ParameterDescriptors = []
      ParameterNames = []
      ParameterAttributeDescriptors = []
      GenericParameterDescriptors = []
      GenericArity = 0
      ValueType = Some eventType
      ReturnDescriptor = None
      ReturnAttributeDescriptors = []
      Visibility = eventVisibility eventDef
      IsStatic = accessor |> Option.map (fun methodDef -> methodDef.IsStatic) |> Option.defaultValue false
      IsAbstract = accessor |> Option.map (fun methodDef -> methodDef.IsAbstract) |> Option.defaultValue false
      IsVirtual = accessor |> Option.map (fun methodDef -> methodDef.IsVirtual) |> Option.defaultValue false
      IsConst = false
      IsReadOnly = false
      ConstantValue = None
      IsExtensionMethod = false
      GetterVisibility = None
      SetterVisibility = None
      AdderVisibility = eventDef.AddMethod |> Option.ofObj |> Option.map methodVisibility
      RemoverVisibility = eventDef.RemoveMethod |> Option.ofObj |> Option.map methodVisibility
      InvokerVisibility = eventDef.InvokeMethod |> Option.ofObj |> Option.map methodVisibility
      GetterContract = None
      SetterContract = None
      AdderContract = eventDef.AddMethod |> Option.ofObj |> Option.map (accessorContract "add")
      RemoverContract = eventDef.RemoveMethod |> Option.ofObj |> Option.map (accessorContract "remove")
      InvokerContract = eventDef.InvokeMethod |> Option.ofObj |> Option.map (accessorContract "invoke")
      Attributes = attributeNames eventDef.CustomAttributes }

  let private buildTypeSkeleton (typeDef: TypeDefinition) =
    let fullName = normalizeName typeDef.FullName

    { Id = fullName
      FullName = fullName
      Name = typeDef.Name
      Namespace = typeDef.Namespace
      DeclaringTypeId = typeDef.DeclaringType |> Option.ofObj |> Option.map (fun declaringType -> normalizeName declaringType.FullName)
      Kind = typeKind typeDef
      GenericArity = typeDef.GenericParameters.Count
      GenericParameterDescriptors = typeDef.GenericParameters |> Seq.map genericParameterDescriptor |> Seq.toList
      Visibility = typeVisibility typeDef
      IsAbstract = typeDef.IsAbstract
      IsSealed = typeDef.IsSealed
      IsReadOnly = hasAttribute "System.Runtime.CompilerServices.IsReadOnlyAttribute" typeDef.CustomAttributes
      IsByRefLike = hasAttribute "System.Runtime.CompilerServices.IsByRefLikeAttribute" typeDef.CustomAttributes
      EnumUnderlyingType = enumUnderlyingType typeDef
      BaseType =
        typeDef.BaseType
        |> Option.ofObj
        |> Option.map (fun baseType ->
          normalizeTypeReferenceName
            baseType
            (nullableFlagsFromAttributes typeDef.CustomAttributes)
            (nullableContextForTypeDefinition typeDef))
      InterfaceNames =
        typeDef.Interfaces
        |> Seq.map (fun interfaceImpl ->
          normalizeTypeReferenceName
            interfaceImpl.InterfaceType
            (nullableFlagsFromAttributes typeDef.CustomAttributes)
            (nullableContextForTypeDefinition typeDef))
        |> sortedDistinct
      Attributes = attributeNames typeDef.CustomAttributes
      MemberFingerprints = []
      Members = [] }

  let private buildTypeModel publicOnly (typeDef: TypeDefinition) =
    let skeleton = buildTypeSkeleton typeDef

    let members =
      seq {
        for fieldDef in typeDef.Fields do
          if shouldIncludeField publicOnly fieldDef then
            yield buildFieldModel skeleton fieldDef

        for propertyDef in typeDef.Properties do
          if shouldIncludeProperty publicOnly propertyDef then
            yield buildPropertyModel skeleton propertyDef

        for eventDef in typeDef.Events do
          if shouldIncludeEvent publicOnly eventDef then
            yield buildEventModel skeleton eventDef

        for methodDef in typeDef.Methods do
          if shouldIncludeMethod publicOnly methodDef then
            yield buildMethodModel skeleton methodDef
      }
      |> Seq.sortBy (fun memberDef -> memberDef.Kind, memberDef.Name, memberDef.Signature)
      |> Seq.toList

    let memberFingerprints =
      members
      |> Seq.map (fun memberDef ->
        match memberDef.Kind with
        | "method" -> $"{memberDef.Kind}:{memberDef.Name}/{memberDef.ParameterTypes.Length}"
        | _ -> $"{memberDef.Kind}:{memberDef.Name}")
      |> sortedDistinct

    { skeleton with
        MemberFingerprints = memberFingerprints
        Members = members }

  let private resourceModel (resource: Resource) =
    match resource with
    | :? EmbeddedResource as embedded ->
        use stream = embedded.GetResourceStream()
        let hash = hashStream stream
        let size = int64 stream.Length

        { Id = embedded.Name
          Name = embedded.Name
          ResourceKind = "embedded"
          Size = Some size
          Sha256 = Some hash }
    | _ ->
        { Id = resource.Name
          Name = resource.Name
          ResourceKind = resource.ResourceType.ToString().ToLowerInvariant()
          Size = None
          Sha256 = None }

  let private enumerateTypes (moduleDef: ModuleDefinition) =
    let rec loop (typeDef: TypeDefinition) =
      seq {
        yield typeDef

        for nestedType in typeDef.NestedTypes do
          yield! loop nestedType
      }

    moduleDef.Types |> Seq.collect loop

  let private loadAssembly (rootPath: string) publicOnly (searchDirectories: string list) (assemblyPath: string) =
    let resolver = new DefaultAssemblyResolver()

    for directory in searchDirectories do
      resolver.AddSearchDirectory directory

    let readerParameters =
      ReaderParameters(ReadSymbols = false, InMemory = true, AssemblyResolver = resolver)

    let assembly = AssemblyDefinition.ReadAssembly(assemblyPath, readerParameters)
    let version = assembly.Name.Version |> Option.ofObj |> Option.map string

    let types =
      enumerateTypes assembly.MainModule
      |> Seq.filter (shouldIncludeType publicOnly)
      |> Seq.map (buildTypeModel publicOnly)
      |> Seq.sortBy (fun typeDef -> typeDef.FullName)
      |> Seq.toList

    let resources =
      assembly.MainModule.Resources
      |> Seq.map resourceModel
      |> Seq.sortBy (fun resource -> resource.Name)
      |> Seq.toList

    { Id = $"{assembly.Name.Name}@{normalizeRelativePath rootPath assemblyPath}"
      Name = assembly.Name.Name
      FileName = Path.GetFileName assemblyPath
      RelativePath = normalizeRelativePath rootPath assemblyPath
      FullPath = assemblyPath
      Version = version
      Attributes = attributeNames assembly.CustomAttributes
      TypeFingerprints = types |> Seq.map (fun typeDef -> typeDef.FullName) |> sortedDistinct
      Types = types
      Resources = resources }

  let loadAssemblies rootPath publicOnly =
    let candidates = candidateAssemblyPaths rootPath
    let searchDirectories = resolverSearchDirectories rootPath candidates
    let rootIsFile = File.Exists rootPath
    let assemblies = ResizeArray<AssemblyModel>()
    let errors = ResizeArray<string>()

    for candidate in candidates do
      match classifyAssemblyCandidate candidate with
      | ManagedAssembly ->
          try
            assemblies.Add(loadAssembly rootPath publicOnly searchDirectories candidate)
          with error ->
            errors.Add($"{candidate}: {error.Message}")
      | NotManagedAssembly when rootIsFile ->
          errors.Add($"{candidate}: not a managed .NET assembly")
      | NotManagedAssembly ->
          ()
      | CandidateError errorMessage ->
          errors.Add($"{candidate}: {errorMessage}")

    { Assemblies =
        assemblies
        |> Seq.sortWith (fun left right ->
          let pathComparison = StringComparer.Ordinal.Compare(left.RelativePath, right.RelativePath)

          if pathComparison <> 0 then
            pathComparison
          else
            let nameComparison = StringComparer.Ordinal.Compare(left.Name, right.Name)

            if nameComparison <> 0 then
              nameComparison
            else
              StringComparer.Ordinal.Compare(left.FullPath, right.FullPath))
        |> Seq.toList
      Errors = errors |> Seq.sortWith (fun left right -> StringComparer.Ordinal.Compare(left, right)) |> Seq.toList }
