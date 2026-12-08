const numeric = ["Numeric predictors in Hmsc XData: {variables}",{variables:"Home"}];
const matched = ["Species IDs in TrData match the columns of Y in order.",{}];
const categorical = ["Categorical traits in TrData: {columns}",{columns:"Life form"}];
const phylo = ["Phylogeny is enabled. Include every species named in Y in the tree or taxonomy table.",{}];
const fields = {family:"probit",formula:"~ Home"};
const trait = {hmsc_use_traits:true,hmsc_TrFormula:"~ ."};
const y = "site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\n";
const x = "site_id,Home\ns1,3\ns2,4\n";
const traits = "species_id,Life form\nsp_a,herb\nsp_b,tree\n";
const phyloSettings = {hmsc_use_phylogeny:true};
const phyloCase = (name, message, raw, files={}, data={})=>({
  ...fields,...data,name,settings:phyloSettings,files,messages:[numeric,phylo],failure:{message,raw}
});
module.exports = [
  [
    {...fields,name:"enabled-traits-without-file",y,x,settings:trait,messages:[
      numeric,["Species traits are enabled, but TrData.csv is missing.",{}]
    ]},
    {...fields,name:"trait-row-count-mismatch",settings:trait,files:{hmsc_Tr_file:"species_id,Life form\nsp_a,herb\n"},messages:[
      numeric,["TrData needs one row per species column in Y. TrData rows: {rows}; Y columns: {species}.",{rows:1,species:2}]
    ]},
    {...fields,name:"trait-id-mismatch",settings:trait,files:{hmsc_Tr_file:"species_id,Life form\nsp_a,herb\nsp_c,tree\n"},messages:[
      ["Trait row IDs do not match the species columns of Y.",{}],numeric,categorical,
      ["Species IDs must match exactly. Missing from TrData: {missing}. Extra in TrData: {extra}.",{missing:"sp_b",extra:"sp_c"}]
    ]},
    {...fields,name:"trait-id-order-mismatch",settings:trait,files:{hmsc_Tr_file:"species_id,Life form\nsp_b,tree\nsp_a,herb\n"},messages:[
      ["Reorder the trait rows to match the species columns of Y.",{}],numeric,categorical,
      ["Align TrData rows with the species columns of Y so Gamma estimates refer to the correct species.",{}]
    ]},
    {...fields,name:"invalid-trait-formula",settings:{...trait,hmsc_TrFormula:"~ ("},files:{hmsc_Tr_file:traits},messages:[
      numeric,matched,categorical,["TrFormula is not a valid R formula: {formula}",{formula:"~ ("}]
    ]},
    {...fields,name:"missing-variable-in-trait-formula",settings:{...trait,hmsc_TrFormula:"~ `Leaf trait`"},messages:[
      numeric,matched,categorical,["Variables in TrFormula are missing from TrData.csv: {columns}",{columns:"Leaf trait"}]
    ]},
    {...fields,name:"trait-design-accepted",settings:trait,checkOnly:true,messages:[numeric,matched,categorical]}
  ],
  [
    phyloCase("enabled-phylogeny-without-file",
      ["No Newick tree or taxonomic rank table was found for the enabled phylogeny setting.",{}],
      "Use phylogeny/taxonomy is enabled, but no Newick tree or taxonomy rank table was found.",{},{y,x}),
    phyloCase("tree-missing-species",
      ["The phylogenetic tree is missing species: {species}",{species:"sp_b"}],
      "Phylogeny tree is missing species: sp_b",
      {hmsc_phylo_file:{name:"qa-tree.nwk",body:"(sp_a:1,sp_c:1);\n"}}),
    phyloCase("taxonomy-missing-species",
      ["The taxonomy table is missing species: {species}",{species:"sp_b"}],
      "Taxonomy file is missing species: sp_b",
      {hmsc_phylo_file:{name:"qa-taxonomy.csv",body:"species,genus,family\nsp_a,A,F\nsp_c,B,G\n"}})
  ]
];
