             //-----------------------------------------------------------
             // DT conversion to CCS values with API request.
             //-----------------------------------------------------------

             shinyjs.convertDt = function(params){
                 var defaultParams = {
                  sample : null,
                  rtlist : null,
                  dtlist : null,
                  mzlist : null,
                  dpgtest : null
                };
                 params = shinyjs.getParams(params, defaultParams);
                  specIndex = 0;


                var dpgtest = params.dpgtest;
                console.log(dpgtest);
                if(dpgtest){
                 rt = 5.00;
                 dt = 4.55;
                 mz = 212.12;
                }
                else {
                       rt = params.rtlist;
                       dt = params.dtlist;
                       mz = params.mzlist;
                       console.log(rt);
                       console.log(dt);
                     console.log(mz);
                    // dt = params.component[3];
                    // mz = params.component[1];
       };
                  // need conversion of string to number:
                  const rt2 = rt.map(function convert(rt) {
                       return (+rt).toFixed(3) / 60;
                     })
                  // dt = (+dt).toFixed(4);
                  // mz = (+mz).toFixed(8);


                  var sampleId = params.sample[0];
                  console.log("sampleID", sampleId);
                  console.log(rt2);

                  function baseUrl() {
                     var srv = document.getElementById("serverurl").value;
                     return "http://" + srv +"/";
                         };

                      function isEmpty(value) {
                          var result = (typeof (value) == 'undefined' || value == null || value.length == 0);
                          return result;
             };

                var urlconvdrifttoccs = baseUrl() + "sampleresults(" + sampleId + ")/spectra/mass.mse/convertdrifttimetoccs";

                const array_length = dt.length;
                console.log(array_length);

                var resconvdrifttoccs = postJSONwithToken(urlconvdrifttoccs, {"drifttimes": dt, "mzs": mz, "charges": Array(array_length).fill(1), "retentiontimes": rt});
                // Shiny.setInputValue("dtscanvalue", dtscanvalue);

                var ccsvalues_array = JSON.stringify(resconvdrifttoccs.responseJSON.value);
                console.log(ccsvalues_array);
                // Export to Shiny
                Shiny.setInputValue("ccsvalues_array", ccsvalues_array);

              }
