const numeric = ["Numeric predictors in Hmsc XData: {variables}",{variables:"Home"}];
const fields = {family:"probit",formula:"~ Home"};
const y = "site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\n";
const x = "site_id,Home\ns1,3\ns2,4\n";
const newdata = "site_id,Home\ns3,5\ns4,6\n";
module.exports = [
  [
    {...fields,name:"prediction-design-files-without-predictors",y,x,checkOnly:true,
      files:{hmsc_newstudy_file:"site_id,plot\ns3,p1\ns4,p2\n",hmsc_newcoords_file:"site_id,x,y\ns3,2,4\ns4,3,5\n"},messages:[
        numeric,
        ["{file} will be ignored because newdata.csv is missing.",{file:"prediction_studyDesign.csv"}],
        ["{file} will be ignored because newdata.csv is missing.",{file:"newcoords.csv"}]
      ]}
  ],
  [
    {...fields,name:"prediction-missing-training-predictors",y,files:{hmsc_newdata_file:newdata},messages:[
      ["Required file: {file}.",{file:"XData.csv"},"","Rows must match Y; columns represent environmental predictors."],
      ["Upload XData.csv to check newdata.csv against the training predictors.",{}]
    ]},
    {...fields,name:"prediction-empty",x,files:{hmsc_newdata_file:"site_id,Home\n"},messages:[
      numeric,["newdata.csv has no rows. Provide data for at least one prediction site or remove the file.",{}]
    ]},
    {...fields,name:"prediction-invalid-formula",formula:"~ (",files:{hmsc_newdata_file:newdata},messages:[
      numeric,["XFormula is not a valid R formula: {formula}",{formula:"~ ("}],
      ["Correct XFormula before checking newdata.csv.",{}]
    ]},
    {...fields,name:"prediction-required-column-missing",files:{hmsc_newdata_file:"site_id,Other\ns3,5\ns4,6\n"},messages:[
      numeric,["newdata.csv is missing columns required by XFormula: {columns}",{columns:"Home"}]
    ]},
    {...fields,name:"prediction-unseen-factor-level",formula:"~ Home + `Life form`",
      x:"site_id,Home,Life form\ns1,3,herb\ns2,4,tree\n",
      files:{hmsc_newdata_file:"site_id,Home,Life form\ns3,5,Home\ns4,6,tree\n"},messages:[
        numeric,
        ["Text columns in XData.csv become numeric if all nonmissing values can be parsed as numbers; otherwise they become factors: {variables}",{variables:"Life form"}],
        ["Categorical predictors in Hmsc XData: {variables}",{variables:"Life form"}],
        ["Column {column} in newdata.csv contains levels not seen in XData.csv: {levels}. Use the same factor levels as XData.csv.",{column:"Life form",levels:"Home"}]
      ]},
    {...fields,name:"prediction-missing-after-coercion",x,
      files:{hmsc_newdata_file:"site_id,Home\ns3,not_numeric\ns4,6\n"},messages:[
        numeric,["newdata.csv contains NA after type conversion. Resolve the missing predictor values before running Hmsc::predict().",{}]
      ]}
  ]
];
