shinyjs.loadFolders = function(divId){
 // function createTree(divId) {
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

         t0 = performance.now();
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
     function showTime(id, url) {
         var dt = Math.round(performance.now() - t0);
         var element = document.getElementById(id);
         var text = id + " (" + dt + "ms)";
         if (url != null)
             text += ", url = " + url;
         element.innerHTML = text;
     }
     //--- using the id selector of jquery is NOT the same as calling document.getElementById()
     var qres = $('#' + divId);
     qres.jstree("destroy");//--- just for "Reload"
     qres.jstree(options);
     qres.on("select_node.jstree", onNodeSelected);
 }
