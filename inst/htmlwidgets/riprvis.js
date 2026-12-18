/* The one riprvis binding: the payload arrives as a JSON string and
 * RiprVis.render() picks the view from its kind and geometry. */
HTMLWidgets.widget({
  name: "riprvis",
  type: "output",

  factory: function (el, width, height) {
    var view = null;
    return {
      renderValue: function (x) {
        if (view) view.destroy();
        view = window.RiprVis.render(el, JSON.parse(x.data), { width: width, height: height });
      },
      resize: function (w, h) {
        width = w;
        height = h;
        if (view) view.resize(w, h);
      }
    };
  }
});
