(* Outer source integration is a stage after analytic master reconstruction.
   Its input retains the original measure, support, measurement binders and
   prescribed continuation. Master values are consumed as supplied.
   Mathematical implementations live here; Integration/Reductions contains
   only their declarations for the source executor. Dimension and regulator
   parameters remain exact throughout this stage. *)
Get[FileNameJoin[{DirectoryName[$InputFileName],"FullyConstrainedMasslessPhaseSpace.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"LinearMomentumConstraints.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"Fourier.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"SeparableFourier.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"Endpoints.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"EulerAffinePowers.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"Euler.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"ScalarShells.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"ScalarEnergySupport.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"BoundaryValues.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalQuadraticCone.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalHomogeneousCone.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalSeparated.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalConvolution.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalDirichletOrbit.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalCompactSphere.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"CausalEuler.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"Integration.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"Collection.wl"}]];
