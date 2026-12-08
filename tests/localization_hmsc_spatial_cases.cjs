const numeric = ["Numeric predictors in Hmsc XData: {variables}",{variables:"Home"}];
const factors = ["Before fitting Hmsc, columns in studyDesign.csv are converted to factors.",{}];
const primary = ["The primary grouping column is {column}.",{column:"Home"}];
const missing = file => ["{file} is missing grouping column {column}.",{file,column:"Home"}];
const align = file => ["{file} must have one row per response or prediction row.",{file}];
const count = (file,reference) => ["{file} must have the same number of rows as {reference}.",{file,reference}];
const prediction = [
  ["Prediction uses {rows} rows from newdata.csv.",{rows:2}],
  ["Prediction columns matched to training XData: {columns}",{columns:"Home"}]
];
const y = "site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\n";
const x = "site_id,Home\ns1,3\ns2,4\n";
const newdata = "site_id,Home\ns3,5\ns4,6\n";
const spatialMode = {mode:"spatial_full"};
const fields = {family:"probit",formula:"~ Home"};
const colSettings = (mode,extra={})=>({hmsc_random_mode:mode,...extra});
const geometry = colSettings("spatial_full",{hmsc_lon_col:"east.coord",hmsc_lat_col:"north.coord"});
const group = colSettings("sample",{hmsc_random_effect_column:"Home"});

module.exports = [
  [
    {...fields,name:"group-design-absent",y,x,settings:group,messages:[
      missing("studyDesign.csv"),numeric,["Grouping mode sample requires studyDesign.csv.",{}]
    ]},
    {...fields,name:"wrong-grouping-column",settings:group,files:{hmsc_study_file:"site_id,Other\ns1,g1\ns2,g2\n"},messages:[
      missing("studyDesign.csv"),numeric,factors,
      ["The primary grouping column {column} is missing from studyDesign.csv. Available columns: {columns}.",{column:"Home",columns:"Other"}]
    ]},
    {...fields,name:"training-design-id-mismatch",settings:group,files:{hmsc_study_file:"site_id,Home\ns1,g1\ns3,g2\n"},messages:[
      ["The IDs in {file} do not match the response or prediction IDs.",{file:"studyDesign.csv"}],numeric,factors,primary
    ]},
    {...fields,name:"training-design-row-count-mismatch",settings:group,files:{hmsc_study_file:"site_id,Home\ns1,g1\n"},messages:[
      align("studyDesign.csv"),numeric,count("studyDesign.csv","Y"),primary
    ]},
    {...fields,name:"missing-group-id",settings:group,files:{hmsc_study_file:"site_id,Home\ns1,g1\ns2,\n"},messages:[
      ["{file} has missing group IDs in column {column}.",{file:"studyDesign.csv",column:"Home"}],numeric,factors,primary
    ]},
    {...fields,name:"only-one-group-id",settings:group,files:{hmsc_study_file:"site_id,Home\ns1,g1\ns2,g1\n"},messages:[
      ["Grouping column {column} needs at least two distinct IDs.",{column:"Home"}],numeric,factors,primary
    ]},
    {...fields,name:"grouping-design-accepted",settings:group,files:{hmsc_study_file:"site_id,Home\ns1,g1\ns2,g2\n"},checkOnly:true,messages:[
      ["Grouping levels: {columns}",{columns:"Home"}],numeric,factors,primary
    ]},
    {...fields,name:"prediction-group-design-absent",settings:group,files:{hmsc_newdata_file:newdata},messages:[
      missing("prediction_studyDesign.csv"),numeric,...prediction,
      ["Prediction with a grouping random effect requires prediction_studyDesign.csv.",{}],factors,primary
    ]},
    {...fields,name:"prediction-group-design-row-count-mismatch",settings:group,files:{hmsc_newstudy_file:"site_id,Home\ns3,g1\n"},messages:[
      align("prediction_studyDesign.csv"),numeric,...prediction,count("prediction_studyDesign.csv","newdata.csv"),factors,primary
    ]}
  ],
  [
    {...fields,name:"spatial-files-absent",y,x,settings:geometry,files:{hmsc_newdata_file:newdata},messages:[
      numeric,...prediction,["Prediction in spatial mode {mode} requires newcoords.csv.",spatialMode],
      ["Spatial mode {mode} requires coordinates.csv.",spatialMode]
    ]},
    {...fields,name:"duplicate-coordinates-and-unrecognised-prediction-columns",settings:geometry,
      files:{hmsc_coord_file:"site_id,x,y\ns1,20,30\ns2,20,30\n",hmsc_newcoords_file:"site_id,Comment,Other\ns3,a,b\ns4,c,d\n"},messages:[
        numeric,...prediction,
        ["Coordinate columns not found. Requested: {x}, {y}. Available: {columns}.",
          {x:"east.coord",y:"north.coord",columns:"Comment, Other"},"newcoords.csv: "],
        ["Detected coordinate columns: {x}, {y}.",{x:"x",y:"y"}],
        ["Some rows have identical coordinates. For a spatial random level, provide one coordinate pair per spatial unit.",{}]
      ]},
    {...fields,name:"nonfinite-coordinate-and-prediction-row-count-mismatch",settings:geometry,
      files:{hmsc_coord_file:"site_id,Home,North\ns1,Inf,30\ns2,21,31\n",hmsc_newcoords_file:"site_id,x,y\ns3,30,40\n"},messages:[
        numeric,...prediction,count("newcoords.csv","newdata.csv"),
        ["Using the first two numeric columns as coordinates: {x}, {y}.",{x:"Home",y:"North"}],
        ["Coordinate values must be numeric and finite.",{}]
      ]}
  ]
];
