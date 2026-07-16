/* cap input rows for the captured run */
options obs=100;

/* upstream assigns WORKX to a local Windows path (library workx "d:/wpswrkx";);
   this bundle keeps the same libref name but points it at WORK so the script
   runs standalone with no external filesystem dependency */
libname workx (work);
