//--- initialize the Google table chart
var timeout;
google.load('visualization', '1', { packages: ['table', 'corechart', 'line'] });

timeout = setInterval(function () {
   if (google.visualization != undefined) {
$(document).ready(function () {





    // createTree('foldersDiv');
    var t0 = performance.now();
    var itemsTable = new itemsTable('itemsDiv');
    var detailsTable = new detailsTable('detailsDiv');
    var samplesTable = new samplesTable('samplesDiv');
    var componentsTable = new componentsTable('componentsDiv');
    var componentDetailsTable = new componentDetailsTable('componentDetailsDiv');
    var channelsTable = new channelsTable('channelsDiv');
    var peaksTable = new peaksTable('peaksDiv');
    var vectorsTable = new vectorsTable('vectorsDiv');
    var vectorPlot = new vectorPlot('vectorDiv');
    var spectrumPlot = new spectrumPlot('spectrumDiv');
    var selectedSample = null;
    var selectedComponent = null;
    var selectedChannel = null;
    var msSpectrumPlotLow = new msSpectrumPlot('msSpectrumDivLow');
    var msSpectrumPlotHigh = new msSpectrumPlot('msSpectrumDivHigh');
    var msSpectrumPlotDtLow = new msSpectrumPlot('msSpectrumDivDtLow');
    var msSpectrumPlotDtHigh = new msSpectrumPlot('msSpectrumDivDtHigh');
    var msSpectrumTimer;

    //-----------------------------------------------------------
    // The rest are functions
    //-----------------------------------------------------------

    function createTree(divId) {
        var options = {
            'core': {
                'multiple': false,
                'animation': 0,
                'data': loadData
            }
        }
        //--- using the id selector of jquery is NOT the same as calling document.getElementById()
        var qres = $('#' + divId);
        qres.jstree("destroy");//--- just for "Reload"
        qres.jstree(options);
        qres.on("select_node.jstree", onNodeSelected);
    }

    function onNodeSelected(e, data) {
        itemsTable.showItems(data.node.id);
        //data.instance.toggle_node(data.node);
    }

    function baseUrl() {
        var srv = document.getElementById("srvInput").value;
        return "http://" + srv +"/";
    }

    function loadData(node, callback) {
        var url = baseUrl() + "folders";
        if (node.id != "#")
            url += "(" + node.id + ")/subfolders";
        url += "?depth=1";

        t0 = performance.now();
        getJSONwithToken(url, function (data) {
            showTime('Folders');
            var nodes = convertToList(data.value);
            callback(nodes);
        });
    }

    function convertToList(folders) {
        var nodes = [];
        for (i = 0; i < folders.length; i++) {
            var node = new folderNode(folders[i]);
            nodes.push(node);
        }
        return nodes;
    }

    //-----------------------------------------------------------
    // folderNode
    //-----------------------------------------------------------
    function folderNode(folder) {
        this.id = folder.id;
        this.parentId = folder.parentId;
        this.folderType = folder.folderType;
        this.path = folder.path;
        this.text = folder.name;
        this.children = true;
        this.icon = "./images/" + this.folderType + ".png";
    }

    function showTime(id, url) {
        var dt = Math.round(performance.now() - t0);
        var element = document.getElementById(id);
        var text = id + " (" + dt + "ms)";
        if (url != null)
            text += ", url = " + url;
        element.innerHTML = text;
    }

    $("#buttonReload").on('click', function () {
        clearInterval(msSpectrumTimer);
        createTree('foldersDiv');
        itemsTable.showItems(null);
    });

    $("#buttonCopy").on('click', function () {
        var token = window.mgr.access_token;
        if (isEmpty(token))
            window.prompt("The token is empty! Did you login?");
        else
            window.prompt("Press Ctrl+C to copy the token to the clipboard:", token);
    });

    $("#buttonNext").on('click', function () {
        itemsTable.showNextItems();
    });

    $("#buttonPrev").on('click', function () {
        itemsTable.showPrevItems();
    });

    function isEmpty(value) {
        var result = (typeof (value) == 'undefined' || value == null || value.length == 0);
        return result;
    }

    //-----------------------------------------------------------
    // itemsTable
    //-----------------------------------------------------------
    function itemsTable(divID) {
        this.tableData = null;
        this.offset = 0;
        this.pageSize = 3000;
        this.folderId = 0;
        this.table = new google.visualization.Table(document.getElementById(divID));
        google.visualization.events.addListener(this.table, 'select', onItemSelected);
        showTime("Items");

        this.showItems = function (folderId) {
            if (folderId == null) {
                samplesTable.getAndShow(null);
                detailsTable.getAndShow(null);
                this.table.clearChart();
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
            t0 = performance.now();
            // var url = baseUrl() + "folders(" + this.folderId + ")/items?$skip=" + this.offset + "&$top=" + this.pageSize;
            var url = baseUrl() + "folders(" + this.folderId + ")/items?$skip=" + this.offset;
            getJSONwithToken(url, function (data) {
                showTime('Items', url);
                itemsTable.fillTable(data.value);
            });
        }

        this.fillTable = function (items) {
            this.tableData = new google.visualization.DataTable();
            this.tableData.addColumn('string', 'Id');
            this.tableData.addColumn('string', 'Id');
            this.tableData.addColumn('string', 'Item Type');
            this.tableData.addColumn('string', 'Item Name');
            this.tableData.addColumn('string', 'Description');
            this.tableData.addColumn('string', 'JSON');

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
                   this.tableData.addRow(row);
                }
                // var rowIndexes = this.tableData.getFilteredRows([{column: 3, maxValue: 0}]); //get rows with 0 values
                // this.tableData.hideRows(rowIndexes); //hide empty rows
            }

            var options = { showRowNumber: true, firstRowNumber: this.offset + 1 };
            //--- to hide columns, create a view out of the data
            //this.table.draw(this.tableData, options);
            var view = new google.visualization.DataView(this.tableData);
            view.hideColumns([1, 5]);
            this.table.draw(view, options);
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

    function onItemSelected(e) {
        var item = itemsTable.getSelectedItem();
        detailsTable.getAndShow(item);
        samplesTable.getAndShow(null);
        // checkForMSe(item);
    }

    //-----------------------------------------------------------
    // detailsTable
    //-----------------------------------------------------------
    function detailsTable(divID) {
        var tableData;
        this.table = new google.visualization.Table(document.getElementById(divID));
        showTime("Details");

        this.getAndShow = function (item) {
            t0 = performance.now();
            showTime("Details");

            if (item == null || item.id == null) {
                this.table.clearChart();
                return;
            }

            var url = baseUrl();
            url += "items(" + item.id + ")";

            getJSONwithToken(url, function (details) {
                showTime('Details', url);
                detailsTable.fillTable(details);
                samplesTable.getAndShow(item);

                if (!item.isEmpty && (item.type == 'SampleResult' || item.type == 'SampleData')) {
                    selectedSample = item;
                    componentsTable.getAndShow(item);
                    channelsTable.getAndShow(item);
                }
            });
        }

        this.fillTable = function (details) {
            tableData = new google.visualization.DataTable();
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
            this.table.draw(tableData, options);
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
        this.table = new google.visualization.Table(document.getElementById(divID));
        google.visualization.events.addListener(this.table, 'select', onSampleSelected);
        showTime("Samples");

        this.getAndShow = function (item) {
            selectedSample = null;
            t0 = performance.now();
            showTime('Samples');

            var hasSamples = !isEmpty(item) && (item.type == 'Analysis' || item.type == 'SampleSet');
            if (!hasSamples) {
                channelsTable.getAndShow(null);
                componentsTable.getAndShow(null);
                this.table.clearChart();
                return;
            }

            var url = baseUrl();
            if (item.type == 'Analysis')
                url += "analyses/" + item.id + "/sampleresults";
            else
                url += "samplesets/" + item.id + "/sampledata";

            getJSONwithToken(url, function (data) {
                showTime('Samples', url);
                samplesTable.fillTable(data.value);
            });
        }

        this.fillTable = function (items) {
            if (isEmpty(items))
                return;

            this.tableData = new google.visualization.DataTable();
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
            var view = new google.visualization.DataView(this.tableData);
            view.hideColumns([1, 2, 10]);
            this.table.draw(view, options);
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
        channelsTable.getAndShow(selectedSample);
        componentsTable.getAndShow(selectedSample);
        // checkForMSe(selectedSample);
    }

    //-----------------------------------------------------------
    // componentsTable
    //-----------------------------------------------------------
    function componentsTable(divID) {
        this.tableData = null;
        this.table = new google.visualization.Table(document.getElementById(divID));
        google.visualization.events.addListener(this.table, 'select', onComponentSelected);
        showTime("Components");

        this.getAndShow = function (sample) {
            t0 = performance.now();
            showTime('Components');

            // if (isEmpty(sample) || sample.type != 'SampleResult') {
            if (isEmpty(sample)) {
                this.table.clearChart();
                return;
            }
            var url = baseUrl() + "sampleresults(" + sample.id + ")/components";
            getJSONwithToken(url, function (data) {
                showTime('Components', url);
                componentsTable.fillTable(data.value);
            });
        }

        this.fillTable = function (components) {
            if (isEmpty(components))
                return;

            this.tableData = new google.visualization.DataTable();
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
            var view = new google.visualization.DataView(this.tableData);
            view.hideColumns([1, 7]);
            this.table.draw(view, options);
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
        this.table = new google.visualization.Table(document.getElementById(divID));
        showTime("ComponentDetails");

        this.getAndShow = function (sample, item) {
            t0 = performance.now();
            showTime("ComponentDetails");

            if (item == null || item.id == null) {
                this.table.clearChart();
                return;
            }
            var url = baseUrl();
            url += "sampleresults(" + sample.id + ")/components(" + item.id + ")";

            getJSONwithToken(url, function (details) {
                showTime('ComponentDetails', url);
                componentDetailsTable.fillTable(details);

            });
        }

        this.fillTable = function (details) {
            tableData = new google.visualization.DataTable();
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
            this.table.draw(tableData, options);
        }

        function add(n1, v1, n2, v2) {
            tableData.addRow([n1, isEmpty(v1) ? '' : v1.toString(), '', n2, isEmpty(v2) ? '' : v2.toString()]);
        }
    }
    //-----------------------------------------------------------
    // channelsTable
    //-----------------------------------------------------------
    function channelsTable(divID) {
        this.tableData = null;
        this.table = new google.visualization.Table(document.getElementById(divID));
        google.visualization.events.addListener(this.table, 'select', onChannelSelected);
        showTime("Channels");

        this.getAndShow = function (sample) {
            vectorsTable.getAndShow(null);
            peaksTable.getAndShow(null);
            this.table.clearChart();

            t0 = performance.now();
            showTime('Channels');

            if (isEmpty(sample))
                return;

            // var sam = sample.type == "SampleResult" ? "sampleresults" : "sampledata";
            var url = baseUrl() + "sampleresults(" + sample.id + ")/channels";
            getJSONwithToken(url, function (data) {

                showTime('Channels', url);
                channelsTable.fillTable(data.value);
            });
        }

        this.fillTable = function (channels) {
            if (isEmpty(channels))
                return;

            this.tableData = new google.visualization.DataTable();
            this.tableData.addColumn('string', 'Channel Name');
            this.tableData.addColumn('string', 'Channel ID');
            this.tableData.addColumn('string', 'Channel Type');
            this.tableData.addColumn('string', 'Detector');
            this.tableData.addColumn('string', 'Is Derived');
            this.tableData.addColumn('string', 'JSON');

            if (!isEmpty(channels)) {
                for (i = 0; i < channels.length; i++) {
                    var channel = channels[i];
                    this.tableData.addRow([channel.name, channel.id.toString(), channel.channelType, channel.detectorType,
                        channel.isDerived.toString(), JSON.stringify(channel)]);
                }
            }

            var options = { showRowNumber: true, firstRowNumber: 1 };
            //--- to hide columns, create a view out of the data
            //this.table.draw(this.tableData, options);
            var view = new google.visualization.DataView(this.tableData);
            view.hideColumns([1, 5]);
            this.table.draw(view, options);
        }

        this.getSelectedChannel = function () {
            var selection = this.table.getSelection();
            if (selection.length > 0) {
                var row = selection[selection.length - 1].row;
                var channel = JSON.parse(this.tableData.getValue(row, 9));
                return channel;
            }
            return null;
        }
    }

    function onChannelSelected(e) {
        selectedChannel = channelsTable.getSelectedChannel();
        peaksTable.getAndShow(selectedChannel);
        vectorsTable.getAndShow(selectedChannel);
    }

    //-----------------------------------------------------------
    // peaksTable
    //-----------------------------------------------------------
    function peaksTable(divID) {
        var tableData;
        this.table = new google.visualization.Table(document.getElementById(divID));
        showTime("Peaks");

        this.getAndShow = function (channel) {
            this.table.clearChart();
            t0 = performance.now();
            showTime('Peaks');

            // if (isEmpty(channel) || isEmpty(selectedSample) || selectedSample.type != "SampleResult")
            if (isEmpty(channel) || isEmpty(selectedSample))
                return;

            var url = baseUrl() + "sampleresults(" + selectedSample.id + ")/channels(" + channel.id + ")/peaks";
            getJSONwithToken(url, function (data) {
                showTime('Peaks', url);
                peaksTable.fillTable(data.value);
            });
        }

        this.fillTable = function (peaks) {
            if (isEmpty(peaks))
                return;

            tableData = new google.visualization.DataTable();
            tableData.addColumn('number', 'Time [min]');
            tableData.addColumn('number', 'Width [s]');
            tableData.addColumn('number', 'Height [Counts]');
            tableData.addColumn('number', 'Area [Counts*s]');
            tableData.addColumn('number', '% Area');

            for (i = 0; i < peaks.length; i++) {
                var peak = peaks[i];
                tableData.addRow([peak.retentionTime, peak.peakWidth, peak.height, peak.area, peak.areaPercentage]);
            }

            var options = { showRowNumber: true, firstRowNumber: 1 };
            this.table.draw(tableData, options);
        }
    }

    //-----------------------------------------------------------
    // vectorsTable
    //-----------------------------------------------------------
    function vectorsTable(divId) {
        this.vectorsUrl = null;
        this.tableData = null;
        this.table = new google.visualization.Table(document.getElementById(divId));
        google.visualization.events.addListener(this.table, 'select', onVectorSelected);
        showTime("Vectors");

        this.getAndShow = function (channel) {
            spectrumPlot.getAndShow(null);
            vectorPlot.getAndShow(null);
            this.table.clearChart();

            t0 = performance.now();
            showTime('Vectors');
            if (isEmpty(channel))
                return;

            var sam = selectedSample.type == "SampleResult" ? "sampleresults" : "sampledata";
            this.vectorsUrl = baseUrl() + sam + "(" + selectedSample.id + ")/channels(" + channel.id + ")/vectors";
            getJSONwithToken(this.vectorsUrl, function (data) {
                showTime('Vectors', vectorsTable.vectorsUrl);
                vectorsTable.fillTable(data.value);
            });
        }

        this.fillTable = function (vectors) {
            if (isEmpty(vectors))
                return;

            this.tableData = new google.visualization.DataTable();
            this.tableData.addColumn('string', 'Name');
            this.tableData.addColumn('string', 'Label');
            this.tableData.addColumn('string', 'Unit');
            this.tableData.addColumn('number', 'LowerBound');
            this.tableData.addColumn('number', 'UpperBound');

            for (i = 0; i < vectors.length; i++) {
                var vector = vectors[i];
                this.tableData.addRow([vector.name, vector.label, vector.unit, vector.lowerBound, vector.upperBound]);
            }

            var options = { showRowNumber: true, firstRowNumber: 1 };
            this.table.draw(this.tableData, options);
        }

        this.getSelectedVector = function () {
            var selection = this.table.getSelection();
            if (selection.length > 0) {
                var row = selection[selection.length - 1].row;
                var vector = { name: this.tableData.getValue(row, 0), label: this.tableData.getValue(row, 1) };
                return vector;
            }
            return null;
        }
    }

    function onVectorSelected(e) {
        var vector = vectorsTable.getSelectedVector();
        vectorPlot.getAndShow(vector);
    }

    //-----------------------------------------------------------
    // vectorPlot
    //-----------------------------------------------------------
    function vectorPlot(divId) {
        var element = document.getElementById(divId);
        this.chart = new google.visualization.LineChart(element);
        google.visualization.events.addListener(this.chart, 'select', onDatapointSelected);
        showTime("Vector");

        this.getAndShow = function (vector) {
            spectrumPlot.chart.clearChart();
            this.chart.clearChart();

            t0 = performance.now();
            showTime('Vector');
            if (isEmpty(vector))
                return;

            var url = vectorsTable.vectorsUrl + "('Retention Time')";
            getJSONwithToken(url, function (vectorX) {
                url = vectorsTable.vectorsUrl + "('" + vector.label + "')";
                getJSONwithToken(url, function (vectorY) {
                    showTime('Vector', url);
                    vectorPlot.show(vectorX, vectorY);
                });
            });
        }

        this.show = function (vectorX, vectorY) {
            var table = new google.visualization.DataTable();
            table.addColumn('number', 'X');
            table.addColumn('number', 'Y');

            var ndp = vectorX.values.length;
            for (n = 0; n < ndp; n++) {
                table.addRow([vectorX.values[n], vectorY.values[n]]);
            }

            var options = {
                title: 'Chromatogram',
                legend: 'none',
                tooltip: { trigger: 'none' },
                hAxis: { title: vectorX.label + ' [' + vectorX.unit + ']' },
                vAxis: { title: vectorY.label + ' [' + vectorY.unit + ']' }
            };

            this.chart.draw(table, options);
        }
    }

    function onDatapointSelected() {
        if (selectedChannel.channelType != "Scanning" && selectedChannel.channelType != "ScanningBlocked")
            return;

        var selection = vectorPlot.chart.getSelection();
        if (selection.length == 1) {
            var index = selection[0].row;
            spectrumPlot.getAndShow(index);
        }
    }

    //-----------------------------------------------------------
    // spectrumPlot
    //-----------------------------------------------------------
    function spectrumPlot(divId) {
        var element = document.getElementById(divId);
        this.chart = new google.visualization.LineChart(element);
        showTime("Spectrum");

        this.getAndShow = function (index) {
            this.chart.clearChart();
            t0 = performance.now();
            showTime('Spectrum');
            if (isEmpty(index))
                return;

            var url = vectorsTable.vectorsUrl.replace("vectors", "scans") + "?rtIndex=" + index;
            if (selectedChannel.channelType == "ScanningBlocked")
                url += "&dtIndex=0";

            getJSONwithToken(url, function (scan) {
                showTime('Spectrum', url);
                spectrumPlot.show(scan);
            });
        }

        this.show = function (scan) {
            var table = new google.visualization.DataTable();
            table.addColumn('number', 'X');
            table.addColumn('number', 'Y');

            var ndp = scan.valuesX.length;
            for (n = 0; n < ndp; n++) {
                table.addRow([scan.valuesX[n], scan.valuesY[n]]);
            }

            var options = {
                title: 'Spectrum',
                legend: 'none',
                tooltip: { trigger: 'none' },
                hAxis: { title: scan.labelX + ' [' + scan.unitX + ']' },
                vAxis: { title: scan.labelY + ' [' + scan.unitY + ']' }
            };

            this.chart.draw(table, options);
        }
    }

    //-----------------------------------------------------------
    // msSpectrumPlot
    //-----------------------------------------------------------
    function msSpectrumPlot(divId) {
        var element = document.getElementById(divId);
        this.chart = new google.visualization.LineChart(element);

        this.clear = function () {
            this.chart.clearChart();
        }

        this.showSpectrum = function (spectrum) {
            var table = new google.visualization.DataTable();
            table.addColumn('number', 'X');
            table.addColumn('number', 'Y');

            // var ndp = spectrum.scanSize[0];
            var ndp = spectrum.masses.length;
            for (n = 0; n < ndp; n++) {
                table.addRow([spectrum.masses[n], spectrum.intensities[n]]);
            }

            var options = {
                title: spectrum.energyLevel + ' energy spectrum at ' + spectrum.retentionTime.toFixed(3) + ' min',
                legend: 'none',
                tooltip: { trigger: 'none' },
                hAxis: { title: 'Observed Mass [m/z]' },
                vAxis: { title: 'Intensity [Counts]' },
                'height':500,
                explorer: {actions: ['dragToZoom', 'rightClickToReset'],maxZoomOut:2, keepInBounds: true},
                tooltip: {isHtml: true}
            };

            this.chart.draw(table, options);
        }
    }

    //-----------------------------------------------------------
    // If the sample contains MSe data, show spectra continuously
    //-----------------------------------------------------------
    function checkForMSe(sample, component) {
        clearInterval(msSpectrumTimer);

        if (isEmpty(sample)) {
           msSpectrumPlotLow.clear();
            msSpectrumPlotHigh.clear();
            return;
        }

        if (typeof (sample.type) != 'undefined' && sample.type != 'SampleResult') {
           msSpectrumPlotLow.clear();
            msSpectrumPlotHigh.clear();
            return;
        }
        specIndex = 1;
        console.log(component);
        rt = component.chromatographic.retentionTime.toFixed(3);

       var urlconvdrifttobin = baseUrl() + "sampleresults(" + sample.id + ")/spectra/mass.mse/convertdrifttimetobin";

       // var return_first;
       // function callbackfunction(response) {
       //    return_first =
       //    // console.log(return_first);
       // };
       var resconvdrifttobin = postJSONwithToken(urlconvdrifttobin, {"drifttimes":[5.204354]});
       var dtscanvalue = JSON.stringify(resconvdrifttobin.responseJSON.value[0]);
       // var dtscanvalue = 33;
       var urlconvbintodrift = baseUrl() + "sampleresults(" + sample.id + ")/spectra/mass.mse/convertbintodrifttime";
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
        var url = baseUrl() + "sampleresults(" + sample.id + ")/spectra/mass.mse?$skip=" + specIndex + "&$top=1" + "&$filter=energyLevel eq 'Low' and retentiontime ge " + (rtlow) + " and retentiontime le " + (rthigh);
        var resLow = getJSONwithToken(url, function (data) {
            spectra = data.value;
            var filteredspectrum = filterSpectrum(spectra);

            msSpectrumPlotDtLow.showSpectrum(filteredspectrum);

            msSpectrumPlotLow.showSpectrum(spectra[0]);
            // msSpectrumTimer = setInterval(showNextSpectrum, 250000);
        });
        var url2 = baseUrl() + "sampleresults(" + sample.id + ")/spectra/mass.mse?$skip=" + specIndex + "&$top=1" + "&$filter=energyLevel eq 'High' and retentiontime ge " + (rtlow) + " and retentiontime le " + (rthigh);
        var resHigh = getJSONwithToken(url2, function (data) {
            spectra = data.value;
            var filteredspectrum = filterSpectrum(spectra);

            msSpectrumPlotDtHigh.showSpectrum(filteredspectrum);

            msSpectrumPlotHigh.showSpectrum(spectra[0]);
            // msSpectrumTimer = setInterval(showNextSpectrum, 250000);
        });

    }
    var specIndex;

    function showNextSpectrum() {
        if (isEmpty(selectedSample)) {
            clearInterval(msSpectrumTimer);
            msSpectrumPlot.clear();
            return;
        }
         var url = baseUrl() + "sampleresults(" + selectedSample.id + ")/spectra/mass.mse?$skip=" + specIndex + "&$top=1" + "&$filter=energyLevel eq 'High' and retentiontime ge 2.98 and retentiontime le 3.00";
                 var res = getJSONwithToken(url, function (data) {
                     spectra = data.value;
                     if (isEmpty(spectra)) {
                         clearInterval(msSpectrumTimer);
                     } else {
                         msSpectrumPlot.showSpectrum(spectra[0]);
                         // specIndex += 1;
                     }
                 });
    }
});
clearInterval(timeout);
}
}, 500);
