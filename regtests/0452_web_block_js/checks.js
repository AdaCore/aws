//  Simulate the user and check the resulting page. The result of each check
//  is sent back to the server.

(function () {
   var lines  = [];
   var alerts = 0;

   window.alert = function () { alerts++; };

   function id(name) { return document.getElementById(name); }

   function click(name) { id(name).click(); }

   function report(name, ok, detail) {
      lines.push(name + ": " + (ok ? "OK" : "NOK " + detail));
   }

   function sleep(ms) {
      return new Promise(function (r) { setTimeout(r, ms); });
   }

   //  Check that value () returns expected, possibly after some time

   async function check(name, value, expected) {
      var current;
      for (var k = 0; k < 40; k++) {
         try {
            current = value();
         } catch (e) {
            current = "exception " + e;
         }
         if (current === expected) break;
         await sleep(50);
      }
      report(name, current === expected, "[" + current + "]");
   }

   function xml(actions) {
      try {
         AWS.Ajax.XML.fromString("<response>" + actions + "</response>");
      } catch (e) {
         return;
      }
   }

   function html(name)  { return function () { return id(name).innerHTML; }; }
   function value(name) { return function () { return id(name).value; }; }

   function href(name) {
      return id(name).getAttribute("href")
         .split(AWS.Context.get()).join("CID");
   }

   function hidden(form) {
      var field = id(form).elements["CTX_WB"];
      return field ? String(field.value == AWS.Context.get()) : "none";
   }

   function options(name) {
      var result = [];
      for (var k = 0; k < id(name).options.length; k++) {
         result.push(id(name).options[k].value + id(name).options[k].text);
      }
      return result.join(",");
   }

   async function context() {
      var first = AWS.Context.get();

      await check("context id", function () { return first.length; }, 40);
      click("next");
      await check("counter 1", html("counter"), "1");
      click("next");
      await check("counter 2", html("counter"), "2");
      click("previous");
      await check("counter 3", html("counter"), "1");
      await check("context changed",
                  function () { return AWS.Context.get() != first; }, true);

      var links = {
         l_rel:   "/page?a=1&CTX_WB=CID#frag",
         l_same:  "http://" + location.host + "/page?CTX_WB=CID",
         l_after: "/page?b=2&CTX_WB=CID",
         l_http:  "http://example.com/",
         l_https: "https://example.com/",
         l_port:  "http://localhost:1/page",
         l_scheme: "https://" + location.host + "/page",
         l_mail:  "mailto:a@example.com",
         l_tel:   "tel:123",
         l_js:    "javascript:void(0)",
         l_frag:  "#frag"
      };

      for (var l in links)
         report("link " + l, href(l) == links[l], href(l));

      report("form in", hidden("f_in") == "true", hidden("f_in"));
      report("form out", hidden("f_out") == "none", hidden("f_out"));
      report("form port", hidden("f_port") == "none", hidden("f_port"));

      ajax_url("ajax in", "/page", "/page?a=1&CTX_WB=CID");
      ajax_url("ajax port", "http://localhost:1/page",
               "http://localhost:1/page?a=1");

      location_url("location in", "/page",
                   location.origin + "/page?CTX_WB=CID");
      location_url("location port", "//localhost:1/page",
                   "http://localhost:1/page");
   }

   //  Check the URL requested by AWS.Ajax.get, nothing is sent

   function ajax_url(name, url, expected) {
      var real    = window.fetch;
      var current = "";

      window.fetch = function (u) {
         current = u;
         return Promise.resolve(new Response(""));
      };

      try {
         AWS.Ajax.get(url, "a=1", function () {});
      } finally {
         window.fetch = real;
      }

      current = current.split(AWS.Context.get()).join("CID");
      report(name, current == expected, current);
   }

   //  Check the URL used by the location action, the page is not left

   function location_url(name, url, expected) {
      var current = "";

      function cancel(event) {
         current = event.destination.url;
         event.preventDefault();
      }

      navigation.addEventListener("navigate", cancel);
      xml('<location url="' + url + '"/>');
      navigation.removeEventListener("navigate", cancel);

      current = current.split(AWS.Context.get()).join("CID");
      report(name, current == expected, current);
   }

   async function actions() {
      xml('<replace id="d1">text</replace>'
          + '<replace id="d2"> <![CDATA[<b id="new">html</b>]]> </replace>'
          + '<replace id="i1">input</replace>'
          + '<replace id="t1">area</replace>');
      await check("replace text", html("d1"), "text");
      await check("replace html", html("d2"), '<b id="new">html</b>');
      await check("replace input", value("i1"), "input");
      await check("replace textarea", value("t1"), "area");

      xml('<replace id="d1"/><replace id="d2">next</replace>');
      await check("replace empty", html("d1"), "");
      await check("replace after empty", html("d2"), "next");

      xml('<clear id="none"/><disabled id="none" value="true"/>'
          + '<select action="clear" id="none"/><reset id="none"/>'
          + '<insert_after id="none">x</insert_after>'
          + '<replace id="d1">reached</replace>');
      await check("unknown ids", html("d1"), "reached");

      xml('<insert_after id="d1"><![CDATA[<i id="ins">x</i>]]>'
          + '</insert_after>');
      await check("insert_after",
                  function () { return id("d1").nextSibling.id; }, "ins");

      xml('<clear id="d1"/><clear id="i1"/>');
      await check("clear", html("d1"), "");
      await check("clear input", value("i1"), "");

      xml('<select action="add" id="s1" option_value="1" option_content="a"/>'
          + '<select action="add" id="s1" option_value="2"'
          + ' option_content="b"/>'
          + '<select action="add" id="s1" option_value="3"'
          + ' option_content="c"/>'
          + '<select action="select" id="s1" option_value="3"/>'
          + '<select action="delete" id="s1" option_value="1"/>');
      await check("select options", function () { return options("s1"); },
                  "2b,3c");
      await check("select value", value("s1"), "3");
      xml('<select action="clear" id="s1"/>');
      await check("select clear", function () { return options("s1"); }, "");

      xml('<radio action="select" id="r2"/><check action="select" id="c1"/>'
          + '<check action="clear" id="c2"/>');
      await check("radio, check", function () {
         return [id("r1").checked, id("r2").checked,
                 id("c1").checked, id("c2").checked].join();
      }, "false,true,true,false");

      xml('<disabled id="i1" value="true"/><read_only id="t1" value="true"/>'
          + '<apply_style id="d1"><attribute id="display" value="none"/>'
          + '<attribute id="color" value="red"/></apply_style>');
      await check("disabled", function () { return id("i1").disabled; }, true);
      await check("read_only", function () { return id("t1").readOnly; },
                  true);
      await check("apply_style", function () {
         var s = getComputedStyle(id("d1"));
         return s.display + " " + s.color;
      }, "none rgb(255, 0, 0)");
      xml('<disabled id="i1" value="false"/>'
          + '<read_only id="t1" value="false"/>');
      await check("enabled",
                  function () { return id("i1").disabled || id("t1").readOnly; },
                  false);

      id("ftext").value = "changed";
      xml('<reset id="form"/>');
      await check("reset", value("ftext"), "50% \u00e9");

      xml('<get url="/echo_get"><parameters value="name=Ajax"/>'
          + '<field id="field"/></get>');
      await check("get", html("out"), "/echo_get field=value name=Ajax");

      xml('<location url="#here"/>');
      await check("location", function () { return location.hash; }, "#here");
   }

   async function macros() {
      click("echo_field");
      await check("JS_ACTION field", html("out"),
                  "/onclick$echo_field field=value p=1");
      click("echo_idx7");
      await check("JS_ACTION index", html("out"), "/onclick$echo_idx7");
      click("echo_url");
      await check("JS_ACTION url", html("out"), "/echo_const p=2");
      click("echo_done");
      await check("JS_ACTION complete", function () { return completed; }, 1);

      click("xml_action");
      await check("action_xml", html("out"),
                  "/onclick$xml_action field=value p=3");
      click("html_field");
      await check("action_replace input", value("hout"),
                  "/onclick$html_field field=value");
      click("html_div");
      await check("action_replace div", html("d1"), "/onclick$html_div");
      await check("action_replace complete",
                  function () { return completed; }, 2);
      click("clear_field");
      await check("action_clear", html("d2"), "");
      click("bound");
      await check("BIND_JS", function () { return bound; }, 1);
   }

   async function serialize() {
      click("echo_form");
      await check("form", html("out"),
                  "/onclick$echo_form area=some text color=blue cy=y go=Go"
                  + " h=a&amp;b size=L text=50% \u00e9");

      for (var v of ["a&b=c", "50%", "a+b", "\u00e9 \u20ac", "#x?y"]) {
         id("field").value = v;
         id("hout").value  = "";
         click("html_field");
         await check("value " + encodeURIComponent(v), value("hout"),
                     "/onclick$html_field field=" + v);
      }
      id("field").value = "value";

      click("echo_list");
      await check("list", html("out"),
                  "/onclick$echo_list list1[]=red list1[]=green");
      xml('<destroy_sortable><list id="list1"/><list id="list2"/>'
          + '</destroy_sortable>');
      await check("destroy_sortable",
                  function () { return id("list1").style.cursor; }, "default");
      xml('<make_sortable><list id="list1"/><list id="list2"/>'
          + '</make_sortable>');
      await check("make_sortable",
                  function () { return id("list1").style.cursor; }, "move");
      xml('<destroy_sortable><list id="list1"/></destroy_sortable>'
          + '<create_sortable><list id="list1"/><list id="list2"/>'
          + '</create_sortable>');
      await check("create_sortable",
                  function () { return id("list1").style.cursor; }, "move");
   }

   async function errors() {
      alerts = 0;
      click("fail");
      await check("failure reported", function () { return alerts; }, 1);
      click("echo_idx7");
      await check("usable after failure", html("out"),
                  "/onclick$echo_idx7");
   }

   async function attributes() {
      var log = [];

      ["aws:before", "aws:after", "aws:error"].forEach(function (name) {
         document.addEventListener(name, function (e) {
            log.push(name.substring(4)
                     + (name == "aws:error" ? e.detail.status : ""));
         });
      });

      //  The context: counter is 1

      var first = AWS.Context.get();

      click("acount");
      await check("attribute context", html("count"), "counter=2");
      report("attribute new context", AWS.Context.get() != first, "");
      click("anext");
      await check("attribute xml", html("counter"), "3");
      click("next");
      await check("attribute and JS_ACTION", html("counter"), "4");

      //  The parameters

      click("inner");
      await check("attribute fields", html("out"),
                  "/onclick$echo_attr c1= field=value multi=1 multi=3 p=1"
                  .replace("c1=", id("c1").checked ? "c1=on" : "c1="));
      click("go2");
      await check("attribute form", html("out"),
                  "POST /onsubmit$echo_aform go=2 t=a&amp;b");
      id("echo_sel").value = "B";
      id("echo_sel").dispatchEvent(new Event("change", {bubbles: true}));
      await check("attribute select", html("out"),
                  "/onchange$echo_sel echo_sel=B");
      id("html_focus").dispatchEvent(new FocusEvent("focus"));
      await check("attribute focus", html("aout"),
                  "/echo_html html_focus=");

      //  Search as you type

      log = [];
      for (var v of ["a", "ab", "abc"]) {
         id("html_search").value = v;
         id("html_search").dispatchEvent(new Event("input", {bubbles: true}));
      }
      await check("attribute delay", html("aout"),
                  "/oninput$html_search html_search=abc");
      await check("attribute one request",
                  function () { return log.join(); }, "before,after");

      //  The first request must be aborted, and the context which has been
      //  changed while waiting for the second must be kept.

      log = [];
      click("html_slow");
      await sleep(100);
      click("html_slow");
      click("acount");
      await check("attribute concurrent", html("count"), "counter=5");
      var current = AWS.Context.get();
      await check("attribute slow", html("aout"), "/slow");
      await check("attribute abort", function () { return log.join(); },
                  "before,before,before,after,after,after");
      report("attribute keep context", AWS.Context.get() == current, "");

      //  Quick clicks: no change of the context can be lost

      click("apost1");
      click("apost1");
      click("apost2");
      click("apost1");
      await check("attribute posts", html("count"), "counter=9");

      //  The second one is not sent, the first has removed the button

      log = [];
      click("apost3");
      click("apost3");
      await check("attribute removed", html("removed"),
                  "POST /onclick$html_removed");
      await sleep(200);
      report("attribute removed once", log.join() == "before,after",
             log.join());

      //  Failure

      log = [];
      alerts = 0;
      click("afail");
      await check("attribute failure", function () { return log.join(); },
                  "before,error500,after");
      report("attribute no change", html("aout")() == "/slow", html("aout")());
      report("attribute no alert", alerts == 0, alerts);

      //  Elements added later

      id("late").innerHTML =
         '<a id="html_late" data-aws-on="click" data-aws-target="late">x</a>';
      click("html_late");
      await check("attribute late", html("late"), "/onclick$html_late");

      //  A canceled request

      log = [];
      id("anext").addEventListener
         ("aws:before", function (e) { e.preventDefault(); });
      click("anext");
      await sleep(200);
      report("attribute canceled", log.join() == "before", log.join());
   }

   //  Move item before or after target with the mouse

   function drag(item, target, below) {
      function send(type, x, y) {
         (type == "pointerdown" ? item : document).dispatchEvent
            (new PointerEvent(type, {bubbles: true, pointerId: 1, button: 0,
                                     clientX: x, clientY: y}));
      }

      target.scrollIntoView();

      var from = item.getBoundingClientRect();
      var to   = target.getBoundingClientRect();

      send("pointerdown", from.left + 2, from.top + 2);
      send("pointermove", from.left + 20, from.top + 2);
      send("pointermove", to.left + 2, below ? to.bottom - 1 : to.top + 1);
      send("pointerup", to.left + 2, to.top + 2);
   }

   async function sortable() {
      var sorted = [];
      document.addEventListener
         ("sort", function (e) { sorted.push(e.target.id); });

      drag(id("list1_red"), id("list1_green"), true);
      report("drag inside",
             AWS.Ajax.serialize("list1") == "list1[]=green&list1[]=red",
             AWS.Ajax.serialize("list1"));
      drag(id("list1_red"), id("list2_blue"), false);
      report("drag outside",
             AWS.Ajax.serialize("list1") + " " + AWS.Ajax.serialize("list2")
             == "list1[]=green list2[]=red&list2[]=blue",
             AWS.Ajax.serialize("list2"));
      report("sort", sorted.join() == "list1,list2,list1", sorted.join());
      drag(id("list1_green"), id("list1_green"), true);
      report("no sort", sorted.length == 3, sorted.join());

      xml('<destroy_sortable><list id="list1"/><list id="list2"/>'
          + '</destroy_sortable>');
      drag(id("list1_red"), id("list1_green"), true);
      report("drag destroyed",
             AWS.Ajax.serialize("list1") == "list1[]=green",
             AWS.Ajax.serialize("list1"));
   }

   //  The functions of Prototype provided by aws_compat.tjs. The expected
   //  results are the ones of the original framework.

   async function compat() {
      function is(name, current, expected) {
         report(name, current === expected, "[" + current + "]");
      }

      function ids(elements) {
         return elements.map(function (e) { return e.id; }).join();
      }

      function ajax(kind, first, second, third) {
         return new Promise(function (r) {
            var given   = kind == "Updater" ? third : second;
            var user    = given.onComplete;
            given.onComplete = function (response, json) {
               if (user) user(response, json);
               r(response);
            };
            if (kind == "Updater") new Ajax.Updater(first, second, third);
            else new Ajax.Request(first, second);
         });
      }

      //  Lookup

      is("$", $("p1") == id("p1") && $(id("p1")) == id("p1"), true);
      is("$ unknown", $("unknown"), null);
      is("$ several", ids($("p1", "p2")), "p1,p2");
      is("$$", ids($$("#box p.x", "#p2")), "p1,p2,p3");
      var seen = [];
      $$("#box p").each(function (e, k) { seen.push(e.id + k); });
      is("$$ each", seen.join(), "p10,p21,p32");
      is("$$ invoke", $$("#box p").invoke("hasClassName", "x").join(),
         "true,false,true");
      is("getElementsBySelector",
         document.getElementsBySelector("#box p").length, 3);

      //  Elements, as methods and as functions

      is("hide", $("p1").hide() == id("p1") && id("p1").style.display,
         "none");
      is("visible", $("p1").visible(), false);
      is("show", $("p1").show().visible(), true);
      Element.toggle("p1");
      is("toggle", Element.visible("p1"), false);
      Element.show("p1");
      is("class names", $("p2").addClassName("a").addClassName("b")
         .removeClassName("a").toggleClassName("c").className, "b c");
      is("setStyle", $("p2").setStyle({marginLeft: "3px"})
         .getStyle("margin-left"), "3px");
      $("p2").setStyle("opacity: 0.5");
      is("opacity", Element.getStyle("p2", "opacity"), 0.5);
      $("p2").writeAttribute("title", "t")
         .writeAttribute({lang: "fr", dir: null});
      is("attributes", $("p2").readAttribute("title") + id("p2").lang, "tfr");
      is("up", $("p1").up().id + $("p1").up("div").id + $("p1").up(1).id
         + $("p1").up("div", 1).id, "boxboxouterouter");
      is("next", $("p1").next().id + $("p1").next(".x").id
         + $("p1").next(1).id + $("p3").next(), "p2p3p3undefined");
      is("previous", $("p3").previous().id + $("p3").previous("p.x").id,
         "p2p1");
      is("down", $("outer").down().id + $("outer").down("p").id
         + $("outer").down("p", 2).id, "boxp1p3");
      is("select", ids($("outer").select("p.x")), "p1,p3");
      is("remove", Element.remove("p3").parentNode, null);

      //  Content

      window.ran = "";
      $("p1").update('<b id="n1">1</b><script>ran += "u";</' + 'script>');
      is("update", id("p1").innerHTML, '<b id="n1">1</b>');
      await check("update script", function () { return ran; }, "u");
      is("update number", $("p1").update(5).innerHTML, "5");
      is("update empty", $("p1").update().innerHTML, "");
      $("p1").insert("m").insert({top: "<i>t</i>", bottom: "b"});
      Insertion.Top("p1", "T");
      Insertion.Bottom("p1", "B");
      is("insert", id("p1").innerHTML, "T<i>t</i>mbB");
      Insertion.Before("p1", '<p id="before"></p>');
      new Insertion.After("p1", '<p id="after"></p>');
      is("insertion", $("p1").previous().id + $("p1").next().id,
         "beforeafter");
      $("after").replace('<u id="new">x</u>');
      is("replace", $("p1").next().id, "new");
      $("p1").update(new Image());
      is("update element", id("p1").firstChild.tagName, "IMG");

      //  Events

      var log = [];
      function handler(e) {
         log.push(this.id + Event.element(e).id + e.findElement("div").id);
         Event.stop(e);
      }
      Event.observe("box", "click", handler);
      Event.observe("box", "click", handler);
      document.observe("click", function () { log.push("no"); });
      $("p2").click();
      is("observe", log.join(), "boxp2box");
      $("box").stopObserving("click", handler);
      $("p2").click();
      is("stopObserving", log.join(), "boxp2box,no");
      $("box").observe("click", handler).stopObserving();
      document.stopObserving("click");
      $("p2").click();
      is("stopObserving all", log.join(), "boxp2box,no");
      $("box").observe("app:done", function (e) {
         log = [e.eventName || e.type, e.memo.n]; });
      $("p2").fire("app:done", {n: 3});
      is("fire", log.join(), "app:done,3");
      is("keys", Event.KEY_RETURN + Event.KEY_ESC, 40);
      is("dom:loaded", window.dom_loaded, 1);

      //  Forms, without the context which has been added by AWS

      id("cform").elements["CTX_WB"].remove();
      is("$F", $F("cf_text") + $F("cf_on") + $F("cf_off") + $F("cf_one"),
         "a&bynull2");
      is("$F multiple", $F("cf_multi").join("|"), "1|3");
      is("getValue", $("cf_text").getValue(), "a&b");
      is("Form.serialize", Form.serialize("cform"),
         "text=a%26b&on=y&one=2&multi=1%2C3&dup=1&dup=2&b=B&go=1");
      is("Form.serialize hash",
         JSON.stringify($("cform").serialize({submit: false})),
         '{"text":"a&b","on":"y","one":"2","multi":["1","3"],'
         + '"dup":["1","2"],"b":"B"}');
      is("Form.serialize submit",
         $("cform").serialize({hash: false, submit: "stop"}).slice(-7),
         "&stop=2");
      is("Field.serialize", Form.Element.serialize("cf_multi"),
         "multi=1&multi=3");
      Field.setValue("cf_multi", ["2"]);
      $("cf_one").setValue("1");
      $("cf_off").setValue(true);
      is("setValue", $F("cf_multi") + $F("cf_one") + $F("cf_off"), "21n");
      Form.disable("cform");
      is("Form.disable", id("cf_text").disabled && id("cf_one").disabled,
         true);
      $("cform").enable();
      is("Form.enable", id("cf_text").disabled, false);
      Form.focusFirstElement("cform");
      is("focusFirstElement", document.activeElement.id, "cf_text");
      Field.clear("cf_text");
      is("Field.clear", Field.present("cf_text"), false);
      Form.reset("cform");
      is("Form.reset", $F("cf_text"), "a&b");
      is("getElements", Form.getElements("cform").length, 11);

      //  Requests

      var order = [];
      var count = {
         onCreate:   function () { order.push("rcreate"); },
         onComplete: function () { order.push("rcomplete"); }
      };
      Ajax.Responders.register(count);
      var response = await ajax("Request", "/echo_html", {
         parameters: {a: "1&2", b: ["x", "y"]},
         onCreate:   function () {
            order.push("create" + Ajax.activeRequestCount); },
         onLoading:  function () { window.loading = 1; },
         onSuccess:  function () { order.push("success"); },
         onFailure:  function () { order.push("failure"); },
         onComplete: function () { order.push("complete"); }});
      is("request post", response.responseText,
         "POST /echo_html a=1&2 b=x b=y");
      await check("request order",
                  function () { return order.join(); },
                  "create0,rcreate,success,complete,rcomplete");
      await check("request loading", function () { return window.loading; }, 1);
      Ajax.Responders.unregister(count);
      is("active requests", Ajax.activeRequestCount, 0);

      response = await ajax("Request", "/echo_html?z=0",
                            {method: "get", parameters: "a=b%20c"});
      is("request get", response.responseText, "/echo_html a=b c z=0");
      is("request status", response.status + response.request.method
         + response.request.success(), "200gettrue");
      is("request header", response.getHeader("Content-Type"), "text/html");

      order = [];
      response = await ajax("Request", "/onclick$fail", {
         method:    "get",
         onSuccess: function () { order.push("success"); },
         onFailure: function () { order.push("failure"); }});
      is("request failure", order.join() + response.status, "failure500");
      order = [];
      await ajax("Request", "/onclick$fail", {
         on500:     function () { order.push("500"); },
         onFailure: function () { order.push("failure"); }});
      is("request on500", order.join(), "500");
      order = [];
      await ajax("Request", "/echo_html", {
         onSuccess:   function () { throw "oops"; },
         onException: function (r, e) { order.push(e); }});
      is("request exception", order.join(), "oops");

      order = [];
      new Ajax.Request("/echo_html", {
         method: "get", asynchronous: false,
         onSuccess: function (r) { order.push(r.responseText); }});
      is("request synchronous", order.join(), "/echo_html");

      response = await ajax("Request", "/compat_json", {method: "get"});
      is("request json", response.responseJSON.n, 12);
      response = await ajax("Request", "/echo_xml", {method: "get"});
      is("request xml", response.responseXML.documentElement.nodeName,
         "response");
      await ajax("Request", "/compat_js", {method: "get"});
      is("request javascript", window.compat_js, 1);
      window.compat_js = 0;
      await ajax("Request", "/compat_js", {method: "get", evalJS: false});
      is("request no javascript", window.compat_js, 0);

      response = await new Promise(function (r) {
         $("cform").request({parameters: {c: 1}, onComplete: r}); });
      is("Form.request", response.responseText,
         "POST /echo_html b=B c=1 dup=1 dup=2 go=1 multi=1 multi=3 none=x"
         + " on=y one=2 text=a&b");

      //  Updaters

      await ajax("Updater", "p1", "/echo_html",
                 {method: "get", parameters: {u: 1}});
      is("updater", id("p1").innerHTML, "/echo_html u=1");
      await ajax("Updater", "p1", "/echo_html",
                 {method: "get", insertion: "top"});
      is("updater insertion", id("p1").innerHTML,
         "/echo_html/echo_html u=1");
      await ajax("Updater", "p1", "/echo_html",
                 {method: "get", insertion: Insertion.After});
      is("updater function", id("p1").nextSibling.nodeValue, "/echo_html");
      await ajax("Updater", {success: "p1", failure: "p2"},
                 "/onclick$fail", {method: "get"});
      is("updater failure", id("p2").innerHTML, "failure");
      ran = "";
      await ajax("Updater", "p1", "/compat_script", {method: "get"});
      await sleep(100);
      is("updater no script", id("p1").innerHTML + ran, "<b>x</b>");
      await ajax("Updater", "p1", "/compat_script",
                 {method: "get", evalScripts: true});
      await check("updater script", function () { return ran; }, "s");

      var periodical = new Ajax.PeriodicalUpdater
         ("p2", "/compat_script", {method: "get", frequency: 0.05,
                                   evalScripts: true});
      ran = "";
      await check("periodical", function () { return ran.length > 2; }, true);
      periodical.stop();
      await sleep(200);
      ran = "";
      await sleep(200);
      is("periodical stop", ran, "");

      //  Lists

      var updated = [];
      var options = {containment: ["cl1", "cl2"], dropOnEmpty: true,
                     onUpdate: function (e) { updated.push(e.id); }};
      Sortable.create("cl1", options);
      Sortable.create("cl2", options);
      is("Sortable.serialize", Sortable.serialize("cl1"),
         "cl1[]=a&cl1[]=b");
      is("Sortable.serialize name",
         Sortable.serialize("cl1", {name: "n"}), "n[]=a&n[]=b");

      if (typeof Prototype == "undefined") {
         drag(id("cl1_a"), id("cl2_c"), false);
         is("Sortable onUpdate",
            updated.join() + " " + Sortable.serialize("cl2"),
            "cl2,cl1 cl2[]=a&cl2[]=c");
         Sortable.destroy("cl1");
         Sortable.destroy("cl2");
         drag(id("cl1_b"), id("cl2_c"), false);
         is("Sortable.destroy", updated.length + Sortable.serialize("cl1"),
            "2cl1[]=b");
      }

      //  The requests of AWS

      order = [];
      Ajax.Responders.register(count);
      AWS.Ajax.replace("/echo_html", "k=1", "p1");
      await check("AWS request", html("p1"), "/echo_html k=1");
      await check("AWS responders", function () { return order.join(); },
                  "rcreate,rcomplete");
      is("AWS active requests", Ajax.activeRequestCount, 0);
   }

   //  A name defined by the application is kept

   async function own_dollar() {
      report("own $", $ === own, "");
      report("own $ others", $F("own") == "v" && id("own").hide() == id("own"),
             "");
   }

   //  Nothing is defined if the application loads its own Prototype

   async function own_prototype() {
      report("own Prototype",
             typeof $F + typeof Form + typeof id("own").hide
             == "undefinedundefinedundefined", "");
      AWS.Ajax.replace("/echo_html", "k=1", "own");
      await check("own Prototype request", value("own"), "/echo_html k=1");
      await check("own Prototype responders",
                  function () { return called.join(); },
                  "onCreate,onComplete");
   }

   //  The checks of each page, given its title

   var pages = {
      "aws.tjs":        [context, actions, macros, serialize, errors,
                         attributes, sortable],
      "aws_compat.tjs": [compat],
      "own $":          [own_dollar],
      "own Prototype":  [own_prototype]
   };

   window.onload = (function (previous) {
      return async function () {
         if (previous) previous();

         var parts = pages[document.title];

         for (var k = 0; k < parts.length; k++) {
            try {
               await parts[k]();
            } catch (e) {
               lines.push("exception " + e);
            }
         }

         await fetch("/result", {
            method: "POST",
            headers: {"Content-Type": "application/x-www-form-urlencoded"},
            body: "page=" + encodeURIComponent(document.title)
               + "&lines=" + encodeURIComponent(lines.join("\n"))
         });
      };
   })(window.onload);
})();
