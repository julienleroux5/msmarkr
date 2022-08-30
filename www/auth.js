
        //
        // document.querySelector(".get").addEventListener("click", getToken, false);
        // document.querySelector(".use").addEventListener("click", useToken, false);
        //
        // function show(data) {
        //     document.querySelector(".results").textContent += JSON.stringify(data, null, 2);
        //     document.querySelector(".results").textContent += '\r\n';
        // }
        // function clear() {
        //     document.querySelector(".results").textContent = "";
        // }



        shinyjs.getToken = function(authorizationUrl){

            var client_id = 'shiny';
            var authorizationUrl = authorizationUrl;
            var redirect_uri = 'http://127.0.0.1:5424';
            var response_type = "token";
            var scope = "unifi";
            // var state = Date.now() + "" + Math.random();
            var state = 1234;

            localStorage["state"] = state;

            var url =
                authorizationUrl + "?" +
                "client_id=" + encodeURI(client_id) + "&" +
                "redirect_uri=" + encodeURI(redirect_uri) + "&" +
                "response_type=" + encodeURI(response_type) + "&" +
                "scope=" + encodeURI(scope) + "&" +
                "state=" + encodeURI(state);
            window.location = url;
        }



       shinyjs.useToken = function(params){



              function show(data) {
                     Shiny.setInputValue("tokenValidated1", data);
                     // Shiny.setInputValue("tokenValidated1", JSON.stringify(data, null, 2));
                  // document.querySelector(".results").textContent += JSON.stringify(data, null, 2);
                  // document.querySelector(".results").textContent += '\r\n';
       }
            // clear();
            var token;

            if (window.location.hash) {
                token = processTokenCallback();
            }

            if (token) {
              // document.querySelector("body").className = "token";
            }
            var xhr = new XMLHttpRequest();
            xhr.onload = function (e) {
                if (xhr.status >= 400) {
                    show({
                        status: xhr.status,
                        statusText: xhr.statusText,
                        wwwAuthenticate: xhr.getResponseHeader("WWW-Authenticate")
                    });
                }
                else {
                    show(JSON.parse(xhr.response));
                }
            };
            xhr.onerror = function (e) {
                console.log(e, xhr);
                show({ error: "unknown http error" });
            };
            xhr.open("GET", "http://10.12.3.154:50034/unifi/v1/folders", true);

            xhr.setRequestHeader("Authorization", "Bearer " + token);
            xhr.send();
            // Shiny.setInputValue("tokenValidated", JSON.stringify(true));
            Shiny.setInputValue("tokenCallback", token);
        }

        function processTokenCallback(){
            var hash = window.location.hash.substr(1);
            var result = hash.split('&').reduce(function (result, item) {
                var parts = item.split('=');
                result[parts[0]] = parts[1];
                return result;
            }, {});

            // show(result);

            // next two lines for dev purpose only, remove later (localstorage is removed when refreshing page)
            var state = 1234;
            localStorage["state"] = state;

            if (!result.error) {
                if (result.state !== localStorage["state"]) {
                      // show("invalid state");
                    return "invalid state";
                }
                else {
                    localStorage.removeItem("state");
                    return result.access_token;
                }
            }
        }
        function getJSONwithToken(url, data, callback) {
            // Shift arguments if data argument was omitted
            if (jQuery.isFunction(data)) {
                callback = data;
                data = undefined;
            }
            var token;

            if (window.location.hash) {
                token = processTokenCallback();
            }
            return $.ajax({
                beforeSend: function (xhr) { xhr.setRequestHeader("Authorization", "Bearer " + token) },
                url: url,
                headers: {'Content-Type': 'application/x-www-form-urlencoded', 'Access-Control-Allow-Origin' : 'http://10.12.3.154:50034/unifi/v1/folders/'},
                type: 'GET',
                dataType: 'json',
                data: data,
                success: callback
            });
        };

        function getBinarywithToken(url, data, callback) {
            // Shift arguments if data argument was omitted
            if (jQuery.isFunction(data)) {
                callback = data;
                data = undefined;
            }
            var token;

            if (window.location.hash) {
                token = processTokenCallback();
            }
            return $.ajax({
                beforeSend: function (xhr) { xhr.setRequestHeader("Authorization", "Bearer " + token) },
                url: url,
                headers: {'Accept': 'application/octet-stream'},
                type: 'GET',
                xhrFields: { responseType: 'arraybuffer'},
                processData: false,
                success: callback
            });
        };

        function postJSONwithToken(url, data, callback) {
            // Shift arguments if data argument was omitted
            if (jQuery.isFunction(data)) {
                callback = data;
                data = undefined;
            }
            var token;

            if (window.location.hash) {
                token = processTokenCallback();
            }
            return $.ajax({
                beforeSend: function (xhr) { xhr.setRequestHeader("Authorization", "Bearer " + token) },
                url: url,
                // headers: {'Content-Type': 'application/x-www-form-urlencoded', 'Access-Control-Allow-Origin' : 'http://10.12.3.154:50034/unifi/v1/folders/'},
                type: 'POST',
                contentType: "application/json",
                dataType: 'json',
                data: JSON.stringify(data),
                // 'processData': false,
                async: false,
                complete: callback
            });
        };
