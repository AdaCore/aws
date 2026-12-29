//  The code specific to this demo: everything else is done with the attributes

(function () {
   var pending = 0;

   //  Display the pending requests, and the last ones in the activity block

   function log(e) {
      var list = document.getElementById("activity_log");
      var item = document.createElement("li");

      item.textContent = e.type + " " + e.detail.method + " " + e.detail.url
         + (e.detail.status ? " (" + e.detail.status + ")" : "");
      if (e.type == "aws:error") item.className = "error";

      list.appendChild(item);
      while (list.children.length > 6) list.firstElementChild.remove();
   }

   function busy(change) {
      pending = pending + change;
      document.body.classList.toggle("busy", pending > 0);
   }

   document.addEventListener("aws:before", function (e) { busy(1); log(e); });
   document.addEventListener("aws:after", function (e) { busy(-1); log(e); });
   document.addEventListener("aws:error", log);

   window.addEventListener("load", function () {
      AWS.Sortable.create(["todo", "done"]);

      AWS.WebSocket.open
         ((location.protocol == "https:" ? "wss://" : "ws://")
          + location.host + "/clock");
   });
})();
