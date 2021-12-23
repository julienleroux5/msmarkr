shinyjs.loadFolders = function(divId){
 // function createTree(divId) {

 // --- initialize the Google table chart
 var timeout;
 // google.load('visualization', '1', { packages: ['table', 'corechart', 'line'] });


 // timeout = setInterval(function () {
    // if (google.visualization != undefined) {
 // $(document).ready(function () {
 var t0 = performance.now();

 var itemsTable = new itemsTable('itemsDiv');
 var detailsTable = new detailsTable('detailsDiv');
 var componentDetailsTable = new componentDetailsTable('componentDetailsDiv');

     var options = {
         'core': {
             'multiple': false,
             'animation': 0,
             'data': loadData
         }
     }

     function onNodeSelected(e, data) {
         itemsTable.showItems(data.node.id);
         //data.instance.toggle_node(data.node);
     }
     function baseUrl() {
        var srv = document.getElementById("serverurl").value;
        return "http://" + srv +"/";
    }
     function loadData(node, callback) {
         var url = baseUrl() + "folders";
         if (node.id != "#")
            url += "(" + node.id + ")/subfolders";
         url += "?depth=1";

         // t0 = performance.now();
         getJSONwithToken(url, function (data) {
            // showTime('Folders');
            var nodes = convertToList(data.value);
            callback(nodes);
         });
     }
     function folderNode(folder) {
         this.id = folder.id;
         this.parentId = folder.parentId;
         this.folderType = folder.folderType;
         this.path = folder.path;
         this.text = folder.name;
         this.children = true;
         this.icon = "./images/" + this.folderType + ".png";
     }
     function convertToList(folders) {
         var nodes = [];
         for (i = 0; i < folders.length; i++) {
             var node = new folderNode(folders[i]);
             nodes.push(node);
         }
         return nodes;
     }
     // function showTime(id, url) {
     //     var dt = Math.round(performance.now() - t0);
     //     var element = document.getElementById(id);
     //     var text = id + " (" + dt + "ms)";
     //     if (url != null)
     //         text += ", url = " + url;
     //     element.innerHTML = text;
     // }
     //--- using the id selector of jquery is NOT the same as calling document.getElementById()
     var qres = $('#' + divId);
     qres.jstree("destroy");//--- just for "Reload"
     qres.jstree(options);
     qres.on("select_node.jstree", onNodeSelected);

     function isEmpty(value) {
         var result = (typeof (value) == 'undefined' || value == null || value.length == 0);
         return result;
     }
     // -----------------------------------------------------------
     // itemsTable
     // -----------------------------------------------------------
     function itemsTable(divID) {
         this.tableData = null;
         this.offset = 0;
         this.pageSize = 3000;
         this.folderId = 0;
         // this.table = new google.visualization.Table(document.getElementById(divID));
         // google.visualization.events.addListener(this.table, 'select', onItemSelected);
         // showTime("Items");

         this.showItems = function (folderId) {
             if (folderId == null) {
                 // samplesTable.getAndShow(null);
                 detailsTable.getAndShow(null);
                 // this.table.clearChart();
                 return;
             }
             this.offset = 0;
             this.folderId = folderId;
             this.getAndShow(0);
         }

         this.showNextItems = function () {
             this.getAndShow(1);
         }

         this.showPrevItems = function () {
             this.getAndShow(-1);
         }

         this.getAndShow = function (direction) {
             this.offset += direction * this.pageSize;
             if (this.offset < 0) {
                 this.offset = 0;
                 return;
             }

             // samplesTable.getAndShow(null);
             detailsTable.getAndShow(null);
             // t0 = performance.now();
             // var url = baseUrl() + "folders(" + this.folderId + ")/items?$skip=" + this.offset + "&$top=" + this.pageSize;
             var url = baseUrl() + "folders(" + this.folderId + ")/items?$skip=" + this.offset;
             getJSONwithToken(url, function (data) {
                 // showTime('Items', url);
                 itemsTable.fillTable(data.value);
                 // console.log(itemsTable.tableData);
                 var output = JSON.stringify(itemsTable.tableData);
                 // console.log(output)
                 Shiny.setInputValue("folders_sel_datatable", output);
             });
         }

         this.fillTable = function (items) {
             this.tableData = [];
             // var titles = ['Id', 'Id', 'Item Type', 'Item Name', 'Description', 'JSON'];
             // this.tableData.push(titles);
             // this.tableData.addColumn('string', 'Id');
             // this.tableData.addColumn('string', 'Id');
             // this.tableData.addColumn('string', 'Item Type');
             // this.tableData.addColumn('string', 'Item Name');
             // this.tableData.addColumn('string', 'Description');
             // this.tableData.addColumn('string', 'JSON');

             for (i = 0; i < items.length; i++) {
                 var row = ["", "", "", "", "", ""];
                 if (!isEmpty(items) && (i < items.length)) {
                     var item = items[i];
                     var json = JSON.stringify(item);
                     // only display sample results
                     if (item.type == "Analysis") {
                        row = [item.idInFolder.toString(), item.id, item.type, item.name, item.description, json];
                     }
                 }
                 if (!isEmpty(row[2])) {
                    // this.tableData.addRow(row);
                    this.tableData.push(row);
                 }
                 // var rowIndexes = this.tableData.getFilteredRows([{column: 3, maxValue: 0}]); //get rows with 0 values
                 // this.tableData.hideRows(rowIndexes); //hide empty rows
             }

             var options = { showRowNumber: true, firstRowNumber: this.offset + 1 };
             //--- to hide columns, create a view out of the data
             //this.table.draw(this.tableData, options);
             // var view = new google.visualization.DataView(this.tableData);
             // view.hideColumns([1, 5]);
             // this.table.draw(view, options);
         }


     }

     //-----------------------------------------------------------
     // detailsTable
     //-----------------------------------------------------------
     function detailsTable(divID) {
         var tableData;
         // this.table = new google.visualization.Table(document.getElementById(divID));
         // showTime("Details");

         this.getAndShow = function (item) {
             // t0 = performance.now();
             // showTime("Details");

             if (item == null || item.id == null) {
                 // this.table.clearChart();
                 return;
             }

             var url = baseUrl();
             url += "items(" + item.id + ")";

             getJSONwithToken(url, function (details) {
                 // showTime('Details', url);
                 detailsTable.fillTable(details);
                 // samplesTable.getAndShow(item);

                 if (!item.isEmpty && (item.type == 'SampleResult' || item.type == 'SampleData')) {
                     selectedSample = item;
                     componentsTable.getAndShow(item);
                     // channelsTable.getAndShow(item);
                 }
             });
         }

         this.fillTable = function (details) {
             // tableData = new google.visualization.DataTable();
             tableData.addColumn('string', 'Property Name');
             tableData.addColumn('string', 'Property Value');
             tableData.addColumn('string', '');
             tableData.addColumn('string', 'Property Name');
             tableData.addColumn('string', 'Property Value');

             add('Id', details.idInFolder, 'Type', details.type);
             add('Name', details.name, 'Description', details.description);
             add('Version', details.version, 'Status', details.status);
             add('Created at', details.createdAt, 'Created by', details.creatorFullName);
             add('Modified at', details.modifiedAt, 'Modified by', details.modifierFullName);
             add('Restored at', details.restoredAt, 'Restored by', details.restoredByFullName);
             add('Locked at', '', 'Locked by', details.lockedByFullname);
             add('AutoExportStatus', details.autoExportStatus, 'Imported', details.imported);
             add('DataOnline', details.dataOnline, 'DataType', details.dataType);
             add('Remark', details.remark, 'Summary', details.summary);

             var options = { showRowNumber: false };
             // this.table.draw(tableData, options);
         }

         function add(n1, v1, n2, v2) {
             tableData.addRow([n1, isEmpty(v1) ? '' : v1.toString(), '', n2, isEmpty(v2) ? '' : v2.toString()]);
         }
     }



         //-----------------------------------------------------------
         // componentDetailsTable
         //-----------------------------------------------------------
         function componentDetailsTable(divID) {
             var tableData;
             // this.table = new google.visualization.Table(document.getElementById(divID));
             // showTime("ComponentDetails");

             this.getAndShow = function (sample, item) {
                 // t0 = performance.now();
                 // showTime("ComponentDetails");

                 if (item == null || item.id == null) {
                     // this.table.clearChart();
                     return;
                 }
                 var url = baseUrl();
                 url += "sampleresults(" + sample.id + ")/components(" + item.id + ")";

                 getJSONwithToken(url, function (details) {
                     // showTime('ComponentDetails', url);
                     componentDetailsTable.fillTable(details);

                 });
             }

             this.fillTable = function (details) {
                 // tableData = new google.visualization.DataTable();
                 tableData.addColumn('string', 'Property Name');
                 tableData.addColumn('string', 'Property Value');
                 tableData.addColumn('string', '');
                 tableData.addColumn('string', 'Property Name');
                 tableData.addColumn('string', 'Property Value');

                 add('Id', details.id.toString(), 'Identification Status', details.componentStatus);
                 add('Name', details.name, 'Formula', details.formula);
                 add('Retention Time', details.chromatographic.retentionTime, 'm/z', details.ms.massToChargeRatio);
                 add('Charge', details.charge, 'Monoisotopic mass', details.monoisotopicMolarMass);
                 add('Drift Time (ms)', details.ims.driftTime, 'CCS', details.ims.collisionCrossSection);
                 add('Detector Counts', details.ms.detectorCounts, 'MS Response', details.ms.msResponse);


                 var options = { showRowNumber: false };
                 // this.table.draw(tableData, options);
             }

             function add(n1, v1, n2, v2) {
                 tableData.addRow([n1, isEmpty(v1) ? '' : v1.toString(), '', n2, isEmpty(v2) ? '' : v2.toString()]);
             }
         }
     // })
 // }
// })
 }


      //-----------------------------------------------------------
      // samplesTable
      //-----------------------------------------------------------
shinyjs.loadSamples = function(folderId){

      var samplesTable = new samplesTable(folderId);

      // this.getSelectedItem = function () {
      //     var selection = this.table.getSelection();
      //     if (selection.length > 0) {
      //         var row = selection[selection.length - 1].row;
      //         var json = this.tableData.getValue(row, 5);
      //         var item = json.length == 0 ? null : JSON.parse(this.tableData.getValue(row, 5));
      //         return item;
      //     }
      //     return null;
      // }
      function samplesTable(folderId) {
          var itemId = folderId[0][0];

          this.tableData = null;
          // this.table = new google.visualization.Table(document.getElementById(divID));
          // google.visualization.events.addListener(this.table, 'select', onSampleSelected);
          // showTime("Samples");

              selectedSample = null;

              function baseUrl() {
                 var srv = document.getElementById("serverurl").value;
                 return "http://" + srv +"/";
             }
              var url = baseUrl();

                  url += "analyses/" + itemId + "/sampleresults";

                  getJSONwithToken(url, function (data) {
                      samplesTable.fillTable(data.value);
                      // console.log(samplesTable.tableData);
                      var output = JSON.stringify(samplesTable.tableData);
                      // console.log(output)
                      Shiny.setInputValue("samples_datatable", output);
                  });

                  function isEmpty(value) {
                      var result = (typeof (value) == 'undefined' || value == null || value.length == 0);
                      return result;
                  }

          this.fillTable = function (items) {
              if (isEmpty(items))
                  return;

              // this.tableData = new google.visualization.DataTable();

              this.tableData = [];

              var row = ["", "", "", "", "", ""];
              for (i = 0; i < items.length; i++) {
                  var item = items[i];
                  var json = JSON.stringify(item);

                  row = [item.idInFolder, item.id, item.type, item.sample.sampleType,
                      item.name, item.description, item.sample.wellPosition, item.sample.acquisitionRunTime,
                      item.sample.injectionVolume, item.sample.replicateNumber, JSON.stringify(item)];
                  this.tableData.push(row);


              }

              var options = { showRowNumber: true, firstRowNumber: 1 };
          }


      }
  }



           //-----------------------------------------------------------
           // componentsTable
           //-----------------------------------------------------------
           shinyjs.loadComponents = function(sampleId){

               console.log(sampleId)
               var componentsTable = new componentsTable(sampleId);

               function componentsTable(sampleId) {
                   var itemId = sampleId[0];
               this.tableData = null;

               function baseUrl() {
                  var srv = document.getElementById("serverurl").value;
                  return "http://" + srv +"/";
              }
               var url = baseUrl();

                   url += "sampleresults(" + itemId + ")/components";

                   getJSONwithToken(url, function (data) {
                       componentsTable.fillTable(data.value);
                       // console.log(componentsTable.tableData);
                       var output = JSON.stringify(componentsTable.tableData);
                       // console.log(output)
                       Shiny.setInputValue("components_datatable", output);
                   });

                   function isEmpty(value) {
                       var result = (typeof (value) == 'undefined' || value == null || value.length == 0);
                       return result;
                   }

               this.fillTable = function (components) {
                   if (isEmpty(components))
                       return;

                   // this.tableData = new google.visualization.DataTable();


                   this.tableData = [];
                   var row = ["", "", "", "", "", ""];

                   if (!isEmpty(components)) {
                       for (i = 0; i < components.length; i++) {
                           var component = components[i];
                           var json = JSON.stringify(component);
                           var response = 0;
                           var counts = 0;
                         if (component.ms != null) {
                           var response = component.ms.msResponse;
                           var counts = component.ms.detectorCounts;
                         }
                           //if (component.identificationStatus == "Identified")
                           row = [component.name, component.id.toString(), component.label, component.comment, component.componentStatus, response, counts, json];
                           this.tableData.push(row);
                       }
                   }

                   var options = { showRowNumber: true, firstRowNumber: 1 };
                   //--- to hide columns, create a view out of the data
                   //this.table.draw(this.tableData, options);
                   // var view = new google.visualization.DataView(this.tableData);
                   // view.hideColumns([1, 7]);
                   // this.table.draw(view, options);
                }

            }

             }

             //-----------------------------------------------------------
             // Show spectra
             //-----------------------------------------------------------
             shinyjs.loadSpectra = function(params){
                 var defaultParams = {
                  sample : null,
                  component : null
                };
                 params = shinyjs.getParams(params, defaultParams);
                  specIndex = 1;
                  // rt = params.component.chromatographic.retentionTime.toFixed(3);
                  rt = params.component[9];
                  // need conversion of string to number:
                  rt = (+rt).toFixed(3);
                  dt = params.component[14];
                  dt = (+dt).toFixed(4);
                  console.log(dt);

                  var sampleId = params.sample;
                  var componentId = params.component[0];

                  function baseUrl() {
                     var srv = document.getElementById("serverurl").value;
                     return "http://" + srv +"/";
                 }

                      function isEmpty(value) {
                          var result = (typeof (value) == 'undefined' || value == null || value.length == 0);
                          return result;
                      }

                var urlconvdrifttobin = baseUrl() + "sampleresults(" + sampleId + ")/spectra/mass.mse/convertdrifttimetobin";

                // var return_first;
                // function callbackfunction(response) {
                //    return_first =
                //    // console.log(return_first);
                // };
                var resconvdrifttobin = postJSONwithToken(urlconvdrifttobin, {"drifttimes":[dt]});
                var dtscanvalue = JSON.stringify(resconvdrifttobin.responseJSON.value[0]);
                // var dtscanvalue = 33;
                var urlconvbintodrift = baseUrl() + "sampleresults(" + sampleId + ")/spectra/mass.mse/convertbintodrifttime";
                var resconvbintodrift = postJSONwithToken(urlconvbintodrift, {"bins":[dtscanvalue]});
                // console.log(resconvbintodrift.success);

                function filterSpectrum(spectra) {
                   var sumscannum = 0;
                   for (i = 0; i < dtscanvalue; i++) {
                      sumscannum = sumscannum + spectra[0].scanSize[i];
                   };
                   var selectedscansize = spectra[0].scanSize[dtscanvalue];

                   var selectedmassesarray = spectra[0].masses.slice(sumscannum,sumscannum+selectedscansize);
                   var selectedintensitiesarray = spectra[0].intensities.slice(sumscannum,sumscannum+selectedscansize);
                   var filteredspectrum = {
                        "intensities": selectedintensitiesarray,
                        "masses": selectedmassesarray,
                        "retentionTime": spectra[0].retentionTime,
                        "energyLevel": spectra[0].energyLevel,
                        "ionizationPolarity": spectra[0].ionizationPolarity
                   };
                   return filteredspectrum;
                };
                var rtlow = rt - 0.02;
                var rthigh = Number(rt) + 0.02;
                var rthigh = rthigh.toFixed(3);
                 // var url = baseUrl() + "sampleresults(" + item.id + ")/spectra/mass.mse/$count";
                 var url = baseUrl() + "sampleresults(" + sampleId + ")/spectra/mass.mse?$skip=" + specIndex + "&$top=1" + "&$filter=energyLevel eq 'Low' and retentiontime ge " + (rtlow) + " and retentiontime le " + (rthigh);
                 var resLow = getJSONwithToken(url, function (data) {
                     spectra = data.value;
                     var filteredspectrum = filterSpectrum(spectra);
                     var output = JSON.stringify(filteredspectrum);

                     Shiny.setInputValue("reslowfilteredspectrum", output);

                     // msSpectrumTimer = setInterval(showNextSpectrum, 250000);
                 });
                 var url2 = baseUrl() + "sampleresults(" + sampleId + ")/spectra/mass.mse?$skip=" + specIndex + "&$top=1" + "&$filter=energyLevel eq 'High' and retentiontime ge " + (rtlow) + " and retentiontime le " + (rthigh);
                 var resHigh = getJSONwithToken(url2, function (data) {
                     spectra = data.value;
                     var filteredspectrum = filterSpectrum(spectra);
                     var output = JSON.stringify(filteredspectrum);

                     Shiny.setInputValue("reshighfilteredspectrum", output);

                     // msSpectrumTimer = setInterval(showNextSpectrum, 250000);
                 });

             }
