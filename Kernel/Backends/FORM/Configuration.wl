(* Shared FORM/TFORM backend schema and per-job native setup. *)
ClearAll[formBackendFailure,formBackendValidation,formBackendSetup];

formBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

formBackendValidation[
  backend : FORMBackend[version_String, data_Association]
] := Module[
  {baseRequired, optional, required, allowed, missing, unknown, flavor},
  baseRequired = {"Executable", "Flavor", "JobDirectory"};
  optional = {"MaxTermSize", "TimeConstraint"};
  missing = Select[baseRequired, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[formBackendFailure[
      "InvalidFORMBackend",
      <|"Version" -> version, "MissingKeys" -> missing|>
    ]]
  ];
  flavor = data["Flavor"];
  If[
    ! MemberQ[{"FORM", "TFORM"}, flavor],
    Return[formBackendFailure[
      "InvalidFORMBackendFlavor",
      <|"Flavor" -> flavor|>
    ]]
  ];
  required = If[
    flavor === "TFORM",
    Append[baseRequired, "Workers"],
    baseRequired
  ];
  allowed = Join[required, optional];
  missing = Select[required, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], allowed];
  If[missing =!= {} || unknown =!= {},
    Return[formBackendFailure[
      "InvalidFORMBackend",
      <|
        "Version" -> version,
        "MissingKeys" -> missing,
        "UnknownKeys" -> unknown
      |>
    ]]
  ];
  If[
    StringTrim[version] === "" ||
      ! StringQ[data["Executable"]] || StringTrim[data["Executable"]] === "" ||
      ! StringQ[data["JobDirectory"]] || StringTrim[data["JobDirectory"]] === "" ||
      (flavor === "TFORM" &&
        (! IntegerQ[data["Workers"]] || data["Workers"] < 1)) ||
      (KeyExistsQ[data, "MaxTermSize"] &&
        (! IntegerQ[data["MaxTermSize"]] || data["MaxTermSize"] < 200)) ||
      (KeyExistsQ[data,"TimeConstraint"] &&
        !(data["TimeConstraint"]===Infinity ||
          (NumberQ[data["TimeConstraint"]] && TrueQ[data["TimeConstraint"]>0]))),
    Return[formBackendFailure[
      "InvalidFORMBackend",
      <|"Backend" -> HoldForm[backend]|>
    ]]
  ];
  backend
];

formBackendValidation[backend_] := formBackendFailure[
  "InvalidFORMBackend",
  <|"Backend" -> HoldForm[backend]|>
];

(* Per-job FORM setup belongs to the caller's resource declaration. The
   header changes storage capacity only; no resource value is inferred from
   an expression, graph label, previous failure or saved result. FORM measures
   MaxTermSize in native words and may enlarge dependent sorting buffers. *)
formBackendSetup[FORMBackend[_, data_Association]] :=
  If[KeyExistsQ[data, "MaxTermSize"],
    "#: MaxTermSize " <> ToString[data["MaxTermSize"], InputForm] <> "\n", ""];

(* Qualifications and rendered text are inspection results, never execution
   credentials. Each public boundary derives one local context from the input. *)
