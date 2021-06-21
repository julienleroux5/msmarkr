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
 var samplesTable = new samplesTable('samplesDiv');
 var componentsTable = new componentsTable('componentsDiv');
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
                 samplesTable.getAndShow(null);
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

             samplesTable.getAndShow(null);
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

         this.getSelectedItem = function () {
             var selection = this.table.getSelection();
             if (selection.length > 0) {
                 var row = selection[selection.length - 1].row;
                 var json = this.tableData.getValue(row, 5);
                 var item = json.length == 0 ? null : JSON.parse(this.tableData.getValue(row, 5));
                 return item;
             }
             return null;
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
                 samplesTable.getAndShow(item);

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
     // samplesTable
     //-----------------------------------------------------------
     function samplesTable(divID) {
         this.tableData = null;
         // this.table = new google.visualization.Table(document.getElementById(divID));
         // google.visualization.events.addListener(this.table, 'select', onSampleSelected);
         // showTime("Samples");

         this.getAndShow = function (item) {
             selectedSample = null;
             // t0 = performance.now();
             // showTime('Samples');

             var hasSamples = !isEmpty(item) && (item.type == 'Analysis' || item.type == 'SampleSet');
             if (!hasSamples) {
                 // channelsTable.getAndShow(null);
                 componentsTable.getAndShow(null);
                 // this.table.clearChart();
                 return;
             }

             var url = baseUrl();
             if (item.type == 'Analysis')
                 url += "analyses/" + item.id + "/sampleresults";
             else
                 url += "samplesets/" + item.id + "/sampledata";

             getJSONwithToken(url, function (data) {
                 // showTime('Samples', url);
                 samplesTable.fillTable(data.value);
             });
         }

         this.fillTable = function (items) {
             if (isEmpty(items))
                 return;

             // this.tableData = new google.visualization.DataTable();
             this.tableData.addColumn('number', 'Id');
             this.tableData.addColumn('string', 'Id');
             this.tableData.addColumn('string', 'Item Type');
             this.tableData.addColumn('string', 'Sample Type');
             this.tableData.addColumn('string', 'Sample Name');
             this.tableData.addColumn('string', 'Description');
             this.tableData.addColumn('string', 'Position');
             this.tableData.addColumn('number', 'Run Time');
             this.tableData.addColumn('number', 'Injection Volume');
             this.tableData.addColumn('number', 'Replicate');
             this.tableData.addColumn('string', 'JSON');

             for (i = 0; i < items.length; i++) {
                 var item = items[i];
                 this.tableData.addRow([item.idInFolder, item.id, item.type, item.sample.sampleType,
                     item.name, item.description, item.sample.wellPosition, item.sample.acquisitionRunTime,
                     item.sample.injectionVolume, item.sample.replicateNumber, JSON.stringify(item)]);
             }

             var options = { showRowNumber: true, firstRowNumber: 1 };
             //--- to hide columns, create a view out of the data
             //this.table.draw(this.tableData, options);
             // var view = new google.visualization.DataView(this.tableData);
             view.hideColumns([1, 2, 10]);
             // this.table.draw(view, options);
         }

         this.getSelectedSample = function () {
             var selection = this.table.getSelection();
             if (selection.length > 0) {
                 var row = selection[selection.length - 1].row;
                 var sample = JSON.parse(this.tableData.getValue(row, 10));
                 return sample;
             }
             return null;
         }

     }

     function onSampleSelected(e) {
         selectedSample = samplesTable.getSelectedSample();
         // channelsTable.getAndShow(selectedSample);
         componentsTable.getAndShow(selectedSample);
         // checkForMSe(selectedSample);
     }


         //-----------------------------------------------------------
         // componentsTable
         //-----------------------------------------------------------
         function componentsTable(divID) {
             this.tableData = null;
             // this.table = new google.visualization.Table(document.getElementById(divID));
             // google.visualization.events.addListener(this.table, 'select', onComponentSelected);
             // showTime("Components");

             this.getAndShow = function (sample) {
                 // t0 = performance.now();
                 // showTime('Components');

                 // if (isEmpty(sample) || sample.type != 'SampleResult') {
                 if (isEmpty(sample)) {
                     // this.table.clearChart();
                     return;
                 }
                 var url = baseUrl() + "sampleresults(" + sample.id + ")/components";
                 getJSONwithToken(url, function (data) {
                     // showTime('Components', url);
                     componentsTable.fillTable(data.value);
                 });
             }

             this.fillTable = function (components) {
                 if (isEmpty(components))
                     return;

                 // this.tableData = new google.visualization.DataTable();
                 this.tableData.addColumn('string', 'Name');
                 this.tableData.addColumn('string', 'ID');
                 this.tableData.addColumn('string', 'Label');
                 this.tableData.addColumn('string', 'Comment');
                 this.tableData.addColumn('string', 'Status');
                 this.tableData.addColumn('number', 'Conc./Response');
                 this.tableData.addColumn('number', 'Detector counts');
                 this.tableData.addColumn('string', 'JSON');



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
                         this.tableData.addRow([component.name, component.id.toString(), component.label, component.comment, component.componentStatus, response, counts, json]);
                     }
                 }

                 var options = { showRowNumber: true, firstRowNumber: 1 };
                 //--- to hide columns, create a view out of the data
                 //this.table.draw(this.tableData, options);
                 // var view = new google.visualization.DataView(this.tableData);
                 view.hideColumns([1, 7]);
                 // this.table.draw(view, options);
              }

                 this.getSelectedComponent = function () {
                    var selection = this.table.getSelection();
                    if (selection.length > 0) {
                        var row = selection[selection.length - 1].row;
                        var component = JSON.parse(this.tableData.getValue(row, 7));
                        return component;
                    }
                    return null;
                }

           }

           function onComponentSelected(e) {
              selectedSample = samplesTable.getSelectedSample();
                selectedComponent = componentsTable.getSelectedComponent();
                // channelsTable.getAndShow(selectedComponent);
                componentDetailsTable.getAndShow(selectedSample, selectedComponent);

                checkForMSe(selectedSample, selectedComponent);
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
