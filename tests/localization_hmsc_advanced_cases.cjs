const y="site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\n";
const x="site_id,Home\ns1,3\ns2,4\n";
const fields={family:"probit",formula:"~ Home"};
const numeric=["Numeric predictors in Hmsc XData: {variables}",{variables:"Home"}];
const coordinates={hmsc_coord_file:"site_id,longitude,latitude\ns1,20,30\ns2,21,31\n"};
const spatial=(mode)=>({hmsc_random_mode:mode});

module.exports=[
  [
    {...fields,name:"duplicate-design-row-id",y,x,files:{hmsc_study_file:"site_id,Home\ns1,g1\ns1,g2\n"},
      messages:[["The first column of the study design must contain unique, nonempty row IDs.",{}]]},
    {...fields,name:"duplicate-design-column-name",files:{hmsc_study_file:"site_id,Home,Home\ns1,g1,g3\ns2,g2,g4\n"},
      messages:[["Study design columns must have unique, nonempty names.",{}]]},
    {...fields,name:"empty-design-column-name",files:{hmsc_study_file:"site_id,Home,\ns1,g1,g3\ns2,g2,g4\n"},
      messages:[["Study design columns must have unique, nonempty names.",{}]]},
    {...fields,name:"primary-and-additional-grouping-use-same-column",addGrouping:true,
      files:{hmsc_study_file:"site_id,Home\ns1,g1\ns2,g2\n"},
      settings:{hmsc_random_mode:"sample",hmsc_random_effect_column:"Home",hmsc_group_col_1:"Home"},
      messages:[["Select one distinct studyDesign.csv column for each grouping level.",{}],numeric,
        ["Before fitting Hmsc, columns in studyDesign.csv are converted to factors.",{}],
        ["The primary grouping column is {column}.",{column:"Home"}]]}
  ],
  [
    {...fields,name:"nngp-server-rejects-zero-neighbours",y,x,files:coordinates,settings:spatial("spatial_nngp"),
      defensiveSettings:{hmsc_nNeighbours:0},messages:[numeric,["NNGP requires nNeighbours >= 1.",{}]]},
    {...fields,name:"gpp-knot-source-information",settings:spatial("spatial_gpp"),checkOnly:true,
      messages:[numeric,["GPP uses valid knot locations from sKnot_file when available; otherwise it attempts to generate them with Hmsc::constructKnots().",{}]]}
  ],
  [
    {...fields,name:"server-rejects-zero-retained-samples",y,x,defensiveSettings:{hmsc_samples:0},messages:[numeric,
      ["Invalid MCMC settings: samples >= 1, transient >= 0, thin >= 1, nChains >= 1 and nParallel >= 1 are required.",{}]]},
    {...fields,name:"prior-minimum-exceeds-maximum",settings:{hmsc_nfMin:"11"},defensiveSettings:{hmsc_samples:50},
      messages:[numeric,["The latent-factor prior must satisfy 0 <= nfMin <= nfMax and nfMax >= 1.",{}]]},
    {...fields,name:"parallelism-and-cross-validation-advice",settings:{hmsc_nParallel:"3",hmsc_nfMin:"1"},
      defensiveSettings:{hmsc_nfolds:1},checkOnly:true,messages:[numeric,
        ["nParallel exceeds nChains. Parallel execution cannot use more processes than there are chains.",{}],
        ["Cross-validation requires at least 2 folds. Set nfolds >= 2 or omit cross-validation outputs.",{}]]}
  ],
  [
    {name:"intercept-only-check-with-unused-complex-column",family:"probit",formula:"~ 1",y,
      x:"site_id,unused\ns1,1+2i\ns2,2+3i\n",checkOnly:true,
      messages:[["Hmsc data and settings check passed.",{}]]}
  ]
];
