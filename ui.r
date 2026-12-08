library(shiny)
library(NPSForVeg)
library(leaflet)
library(shinyjs)
library(DT)
library(bslib)
library(htmltools)

# TRUE when cycles.csv defines cycles per park (not all cycles/parks match)
CYCLES_BY_PARK <- "Unit_Code" %in% base::names(utils::read.csv(base::file.path("Data", NETWORK, "Cycles.csv"), nrows = 1))

shiny::navbarPage(
  title=htmltools::HTML(base::paste0(
    base::switch(NETWORK,
                 NCRN="National&nbsp;Capital&nbsp;Region&nbsp;Network",
                 ERMN="Eastern&nbsp;Rivers&nbsp;and&nbsp;Mountains&nbsp;Network",
                 MIDN="Mid-Atlantic&nbsp;Network",
                 NETN="Northeast&nbsp;Temperate&nbsp;Network"),
                 #SHEN="Shenandoah&nbsp;National&nbsp;Park"),
    "<wbr> Forest&nbsp;Vegetation")),
  position = "static-top", inverse=TRUE, collapsible = TRUE, fluid=TRUE, windowTitle = base::paste(NETWORK, "Forest Vegetation"),
  theme="https://www.nps.gov/lib/bootstrap/3.3.2/css/nps-bootstrap.min.css", id="MainNavBar",
  
  htmltools::tags$head(shiny::includeCSS("./www/mapstyles.css"),
                       shiny::includeScript("https://www.nps.gov/common/commonspot/templates/js/federated-analytics.js"),
                       htmltools::tags$style(
                         htmltools::HTML("
  /* global */
      .action-button {white-space: normal !important; word-wrap: break-word !important;}
 
      body {padding-top: 80px;}
      html, body {overflow-x: hidden; max-width: 100%;}
 
      .navbar {
        position: fixed !important;
        top: 0 !important;
        left: 0 !important;
        right: 0 !important;
        z-index: 2000 !important;
        min-height: auto !important;
        padding-top: 1.5rem;
        padding-bottom: 1.5rem;}
 
      .navbar-inverse .navbar-brand {
        font-size: calc(1.5rem + 1.5vw);
        font-family: 'Times New Roman';
        color: #fff !important;
        line-height: 1.0;
        padding-left: 1rem;
        margin: 0;
        pointer-events:none;}
 
      .navbar-header {
        display: flex;
        align-items: center;
        justify-content: space-between;
        width: 100%;
        float: none;
        gap: clamp(0.5rem, 1vw, 1rem);}
 
      .navbar-header .navbar-brand {
        order: 1;
        text-align: left;
        margin: 0;
        display: flex;
        align-items: center;}
 
      .navbar-header .navbar-toggle {
        order: 2;
        align-items: center;
        margin-left: auto;
        margin-right: clamp(0.5rem, 2vw, 2rem);
        display: inline-flex !important;
        flex-direction: column;
        justify-content: center;
        margin-top: 0 !important;
        margin-bottom: 0 !important;
        padding: 0 !important;}
 
      .navbar-toggle {border: none !important;}
      .navbar-toggle:hover,
      .navbar-toggle:active,
      .navbar-toggle:focus {
        background: transparent !important;
        border: none !important;
        box-shadow: none !important;
        outline: none !important;}
      .navbar-toggle > span:not(.icon-bar) { display: none !important; }
      .navbar-toggle::before,
      .navbar-toggle::after { content: none !important; display: none !important; }
      .navbar-toggle .icon-bar {
        display: block !important;
        width: 1.6em;
        height: 0.10em;
        background-color: #fff !important;}
      .navbar-toggle .icon-bar + .icon-bar { margin-top: 0.4em; }
 
      .navbar-collapse {
        position: absolute !important;
        top: 100% !important;
        left: 0 !important;
        right: 0 !important;
        z-index: 1999 !important;
        background-color: #000 !important;
        padding: 0.5rem 1.5rem !important;
        overflow: hidden !important;}
      .navbar-collapse.collapse {display: none !important;}
      .navbar-collapse.in {display: block !important;}
 
      .navbar-nav {
        display: flex;
        float: none !important;
        align-items: left;
        gap: 0.75rem;
        flex-direction: column;
        margin: 0;
        margin-top: 0 !important;}
      .navbar-nav > li:has(> a:empty) {
        display: none !important;}
      .navbar-nav .dropdown-menu {
        position: static !important;
        float: none !important;
        margin-top: 0 !important;
        display: none;
        border: none;
        box-shadow: none;
        background: #000;
        margin-left: 1.5rem;}
      .navbar-nav .dropdown.open > .dropdown-menu {display: block;}
      .navbar-nav > li > a,
      .navbar-nav .dropdown-menu > li > a{
        font-family: 'Times New Roman' !important;
        font-size: calc(.75em + .75vw) !important;
        color: #fff !important;}
      .navbar-nav > li > a:empty {
        display: none !important;
        visibility: hidden !important;
        height: 0 !important;
        padding: 0 !important;
        margin: 0 !important;}
      .navbar.navbar-inverse .navbar-nav li.dropdown.open a.dropdown-toggle .caret {
        transform: scaleY(-1) translateX(-2px);
        align-self: center !important;
        margin-left: 0.35rem;}
      .navbar.navbar-inverse .navbar-nav > li.dropdown > a.dropdown-toggle {
        display: flex !important;
        align-items: center !important;
        width: 100% !important;
        padding: 0.75rem 1.25rem !important;}
      .navbar-inverse .navbar-nav > li > a {padding: 0.75rem 1.25rem;}
      .navbar-inverse .navbar-nav > li > a:hover,
      .navbar-nav .dropdown-menu > li > a:hover {
        color: #fff !important;
        background-color: #916800 !important;}
      .navbar-nav .dropdown-menu > li > a:focus,
      .navbar-nav .dropdown-menu > li > a:active {
        outline: 0 !important;}
      .navbar-nav .dropdown-menu > .active > a,
      .navbar-nav .dropdown-menu > .active > a:hover,
      .navbar-nav .dropdown-menu > .active > a:focus {
        background-color: transparent;
        color: #fff !important;}
 
      #MainNavBar .tab-content {overflow-x: hidden;}
 
      .selectize-control .selectize-input {
        position: relative;}
      .selectize-control .selectize-input::after {
        margin-top: 0 !important;
        margin-right: 0 !important;
        position: absolute;
        right: 1rem !important;
        transform: translateY(-50%);}
      .selectize-dropdown {z-index: 10800 !important;}
      .selectize-dropdown-content {
        max-height: 45vh;
        overflow-y: auto;
        -webkit-overflow-scrolling: touch;}
    
    /* plotly icon colors */
      .js-plotly-plot .plotly .modebar-btn .icon path,
      .js-plotly-plot .plotly .modebar-btn.active .icon path {
        fill: rgba(68, 68, 68, 0.6) !important;}
      .js-plotly-plot .plotly .modebar-btn:hover .icon path {
        fill: rgba(68, 68, 68, 0.85) !important;}
 
/* shared features across tabs */

    /* display options popup (dens, ts, iv) */
    
      #densOptionsBox, #tsOptionsBox, #ivOptionsBox {width: min(92vw, 900px) !important;}
      #densOptionsBox .shiny-flow-layout, #tsOptionsBox .shiny-flow-layout, #ivOptionsBox .shiny-flow-layout {
        display: flex;
        flex-wrap: wrap;
        justify-content: center;
        align-items: flex-start;
        width: 100%;}
      #densOptionsBox .shiny-flow-layout > *,
      #tsOptionsBox .shiny-flow-layout > * {
        padding-right: 0 !important;
        padding-bottom: 0 !important;
        display: flex !important;
        justify-content: center !important;}
      .info-popup-box .selectize-dropdown {
        position: static !important;
        width: 100% !important;
        margin-top: 4px;}
      .info-popup-box:has(.selectize-control.dropdown-active) {
        max-height: min(95vh, calc(100vh - 40px)) !important;
        overflow-y: auto !important;
        transition: max-height 0.2s ease;}
      
    /* info icon/popup (map, dens, ts, iv, sp list) */
    
      .info-icon-btn {
        position: absolute;
        top: 8px;
        right: 8px;
        width: 28px;
        height: 28px;
        border-radius: 50%;
        background-color: #f0f0f0;
        color: #555;
        border: 1px solid #ddd;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 16px;
        font-weight: bold;
        cursor: pointer;
        z-index: 30;
        transition: background-color 0.2s ease, color 0.2s ease;}
      .info-icon-btn:hover {
        background-color: #e0e0e0;
        color: #222;}
      .info-popup-overlay {
        position: fixed;
        top: 0;
        left: 0;
        width: 100%;
        height: 100%;
        background-color: rgba(0, 0, 0, 0.4);
        z-index: 10699;
        display: none;}
      .info-popup-overlay.active {display: block;}
      .info-popup-box {
        position: fixed;
        top: 50%;
        left: 50%;
        transform: translate(-50%, -50%);
        width: min(90vw, 700px);
        max-height: min(80vh, calc(100vh - 100px));
        overflow-y: auto;
        background-color: #ffffff;
        border-radius: 8px;
        box-shadow: 0 4px 20px rgba(0, 0, 0, 0.3);
        z-index: 10700;
        padding: clamp(16px, 4vw, 24px);
        box-sizing: border-box;
        display: none;}
      .info-popup-box.active {display: block;}
      .info-popup-close {
        position: absolute;
        top: 12px;
        right: 16px;
        font-size: 24px;
        cursor: pointer;
        color: #888;
        border: none;
        background: none;}
      .info-popup-close:hover {color: #333;}

      .about-tab-buttons {
        display: flex;
        gap: 8px;
        margin-bottom: 16px;
        border-bottom: 1px solid #ddd;}
      .about-tab-btn {
        background: none;
        border: none;
        padding: 8px 14px;
        font-size: 14px;
        font-weight: 600;
        color: #666;
        cursor: pointer;
        border-bottom: 2px solid transparent;}
      .about-tab-btn.active {
        color: #2c3e50;
        border-bottom: 2px solid #2c3e50;}
      .about-tab-panel {display: none;}
      .about-tab-panel.active {display: block;}
      .about-appears-on {color: #999;}
      
    /* required field */
      #MapPark-label::after, #MapGroup-label::after, #MapCycles-label::after,
      #MapValues-label::after, #MapSpecies-label::after,
      #TreeStatus-label::after,
      #densPark-label::after, #densGroup-label::after,
      #densCycles-label::after, #densvalues-label::after,
      #densSpecies-label::after,
      #tsPark-label::after, #tsGroup-label::after,
      #tsValues-label::after, #tsSpecies-label::after,
      #IVPark-label::after, #IVGroup-label::after,
      #IVCycles-label::after, #IVSpecies-label::after,
      #SpListPark-label::after {
        content: ' *'; color: red; font-weight: bold;}
 
    /* sidebar (dens, ts, iv, sp list) */
    
      .sidebar-col-outer {
        position: relative;
        float: left;
        box-sizing: border-box;
        transition: width 0.5s ease;
        overflow: visible;}
      .sidebar-col-outer.collapsed {
        width: 24px !important;
        padding-left: 0 !important;
        padding-right: 0 !important;}
      .sidebar-slide-wrap {
        position: relative;
        width: 100%;
        opacity: 1;
        max-height: 2000px;
        overflow: hidden;
        transition: margin-left 0.5s ease, max-height 0.5s ease;}
      .sidebar-slide-wrap.collapsed {
        margin-left: -2000px;
        max-height: 0;}
      .sidebar-toggle-tab {
        position: absolute;
        top: 50%;
        transform: translateY(-50%);
        right: -5px;
        width: 20px;
        height: 72px;
        background-color: #7c8f4f;
        color: #ffffff;
        border: none;
        border-radius: 0 8px 8px 0;
        cursor: pointer;
        z-index: 20;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 16px;
        box-shadow: 1px 0 4px rgba(0, 0, 0, 0.2);
        transition: background-color 0.2s ease, color 0.2s ease;}
      .sidebar-toggle-tab:hover {
        background-color: #6b7d43;
        color: #ffffff;}
      .collapsible-main-panel {
        float: left;
        box-sizing: border-box;
        transition: none;
        padding-left: 10px !important;}
      .collapsible-main-panel.main-full-width {width: calc(100% - 24px) !important;}
      @media (min-width: 1025px) {
      .sidebar-col-outer {min-height: calc(100vh - 80px);}}
          
    /* summary report (dens, ts, iv) */
    
      .report-body {
        max-height: 0;
        overflow: hidden;
        transition: max-height 0.3s ease;}
      .report-body.open {
        max-height: 70vh;
        overflow-y: auto;
        transition: max-height 0.5s ease;}
      .report-caret {
        display: inline-block;
        transition: transform 0.3s ease;
        transform: rotate(-90deg);}
      .report-caret.open {transform: rotate(0deg);}
 
    /* sidebar border across app */
    
      #densSlideWrap .panel.panel-default,
      #tsSlideWrap .panel.panel-default,
      #ivSlideWrap .panel.panel-default,
      #mapSlideWrap .panel.panel-default,
      #spSlideWrap .panel.panel-default {
        border-color: #7c8f4f !important;}
    
    /* sidebar picklist across app */
    
      #mapFiltersSidebar .selectize-dropdown,
      #densSlideWrap .selectize-dropdown,
      #tsSlideWrap .selectize-dropdown,
      #ivSlideWrap .selectize-dropdown,
      #spSlideWrap .selectize-dropdown {
        position: static !important;
        width: 100% !important;
        margin-top: 4px;}
 
  /* map */
    /* layout */
    
      #MainNavBar .tab-content > .tab-pane[data-value=\"Map\"] {
        padding: 0 !important;
        margin: 0 !important;
        overflow: hidden !important;}
      #mapMain {
        padding: 0 !important;
        margin: 0 !important;
        position: fixed !important;
        top: 80px !important;
        left: 0 !important;
        right: 0 !important;
        bottom: 0 !important;
        width: 100% !important;
        overflow: hidden !important;}
      #MapControlPanel.panel.panel-default {
        border-radius: 4px !important;}
      
      .hover-popup, .hover-popup * {pointer-events: none !important;}
 
    /* control panel side bar */
    
      .map-sidebar-overlay {
        position: fixed;
        top: 0; left: 0; width: 100%; height: 100%;
        background-color: rgba(0,0,0,0.25);
        z-index: 10500;
        display: none;}
      .map-sidebar-overlay.active { display: block; }
      .map-sidebar {
        position: fixed;
        top: 80px;
        left: -340px;
        bottom: 0;
        width: 340px;
        max-width: 85vw;
        background-color: #ffffff;
        box-shadow: 3px 0 15px rgba(0,0,0,0.3);
        z-index: 10600;
        transition: left 0.3s ease;
        display: flex;
        flex-direction: column;
        overflow: hidden; 
        will-change: left;
        backface-visibility: hidden;}
      .map-sidebar.active { left: 0; }
      .map-sidebar-scroll {
        overflow-y: auto;
        min-height: 0;
        padding: 16px;
        flex: 1;}
      .map-sidebar .selectize-dropdown {z-index: 10700 !important;}
      .map-sidebar-toggle-tab {
        position: fixed;
        top: calc(50vh + 40px);
        transform: translateY(-50%);
        left: 0;
        width: 20px;
        height: 72px;
        background-color: #7c8f4f;
        color: #ffffff;
        border-radius: 0 8px 8px 0;
        cursor: pointer;
        z-index: 10700;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 16px;
        box-shadow: 1px 0 4px rgba(0, 0, 0, 0.2);
        transition: left 0.3s ease, background-color 0.2s ease;}
      .map-sidebar-toggle-tab:hover {background-color: #6b7d43;}
      .map-sidebar.active + .map-sidebar-toggle-tab {left: min(340px, 85vw);}
      #mapContainer,
      #mapOverlayWrap {transition: left 0.3s ease;}
      @media (min-width: 1025px) {
        .map-sidebar.active ~ #mapContainer,
        .map-sidebar.active ~ #mapOverlayWrap {left: 340px !important;}}
 
    /* round icon buttons */

      .map-round-icon-btn {
        width: 34px; height: 34px;
        background-color: #ffffff;
        border: none;
        border-radius: 50%;
        box-shadow: 0 1px 5px rgba(0,0,0,0.4);
        cursor: pointer;
        display: flex; align-items: center; justify-content: center;
        font-size: 16px; color: #555;
        text-decoration: none;
        outline: none;}
      .map-round-icon-btn:hover { background-color: #f4f4f4; color: #222; }
      .map-round-icon-btn:focus,
      .map-round-icon-btn:active { outline: none; box-shadow: 0 1px 5px rgba(0,0,0,0.4); }

      .map-info-leaflet-control {
        width: 34px;
        height: 34px;
        border-radius: 50% !important;
        overflow: hidden;
        box-shadow: none !important;}

      .map-info-leaflet-control a,
      .map-controls-leaflet-control a,
      .plotsize-picker a {
        border-bottom: none !important;
        border: none !important;}

    /* hamburger control */
      .map-controls-leaflet-control {
        width: 42px !important;
        height: 42px !important;
        border-radius: 4px !important;
        overflow: visible;
        border: none !important;
        box-shadow: none !important;
        background: transparent !important;
        margin-top: 13px !important;}

      .map-controls-leaflet-control .map-round-icon-btn {
        width: 42px !important;
        height: 42px !important;
        font-size: 24px !important;
        border-radius: 4px !important;
        display: flex !important;
        align-items: center !important;
        justify-content: center !important;
        line-height: 1 !important;
        box-shadow: 0 0 0 2px rgba(0,0,0,0.2) !important;}
 
    /* bottom left tile layers selection */
    
      .gmaps-style-basepicker {
        display: flex;
        align-items: flex-end;
        gap: 6px;}
      .gmaps-toggle {
        width: 76px; height: 76px;
        border-radius: 6px;
        box-shadow: 0 1px 6px rgba(0,0,0,0.45);
        cursor: pointer;
        background-size: cover;
        background-position: center;
        background-color: #ddd;
        border: 2px solid #fff;
        display: flex; align-items: flex-end; justify-content: center;
        font-size: 11px; color: #fff; font-weight: bold;
        text-shadow: 0 1px 3px rgba(0,0,0,0.9);
        padding-bottom: 4px;}
      .gmaps-strip {
        display: none;
        gap: 6px;
        background: #fff;
        padding: 6px;
        border-radius: 6px;
        box-shadow: 0 1px 5px rgba(0,0,0,0.4);}
      .gmaps-strip.open { display: flex; }
      .gmaps-swatch {
        width: 64px; height: 64px;
        border-radius: 4px;
        cursor: pointer;
        border: 2px solid transparent;
        background-size: cover;
        background-position: center;
        background-color: #ddd;
        display: flex; align-items: flex-end; justify-content: center;
        font-size: 10px; color: #fff; font-weight: bold;
        text-shadow: 0 1px 3px rgba(0,0,0,0.9);
        padding-bottom: 3px;}
      .gmaps-swatch.active { border-color: #4a90d9; }
      @media (max-width: 600px) {
        .gmaps-style-basepicker {
          flex-direction: column-reverse;
          align-items: flex-start;}
        .gmaps-strip {
          flex-direction: column;}}
 
    /* plot size slider */
    
      .plotsize-picker {
        display: flex;
        align-items: center;
        justify-content: flex-end;
        width: 34px;
        height: 34px;
        border-radius: 50% !important;
        overflow: hidden;
        box-shadow: none !important;}
      .plotsize-picker.plotsize-expanded {
        width: auto;
        height: auto;
        border-radius: 6px;
        overflow: visible;}
      .plotsize-toggle {
        gap: 3px;
        cursor: pointer;
        outline: none;}
      .plotsize-toggle:hover { background-color: #f4f4f4; color: #222; }
      .psdot {
        display: inline-block;
        border-radius: 50%;
        background-color: #555;}
      .psdot-sm { width: 3px; height: 3px; }
      .psdot-md { width: 5px; height: 5px; }
      .psdot-lg { width: 7px; height: 7px; }
      .plotsize-strip {
        display: none;
        flex-direction: column;
        justify-content: center;
        background: #fff;
        border-radius: 6px;
        box-shadow: 0 1px 5px rgba(0,0,0,0.4);
        padding: 4px 10px;
        width: 220px;
        height: 52px;
        box-sizing: border-box;
        overflow: hidden;}
      .plotsize-expanded .plotsize-toggle { display: none; }
      .plotsize-expanded .plotsize-strip { display: flex; }
      .plotsize-endlabel-row {
        display: flex;
        justify-content: space-between;
        margin-top: 2px;}
      .plotsize-label {
        font-size: 11px;
        font-weight: bold;
        color: #555;
        white-space: nowrap;
        margin-bottom: 0;}
      .plotsize-slider {
        width: 100%;
        cursor: pointer;
        -webkit-appearance: none;
        appearance: none;
        height: 2px;
        background: #ddd;
        border-radius: 2px;
        outline: none;}
      .plotsize-slider::-webkit-slider-thumb {
        -webkit-appearance: none;
        appearance: none;
        width: 10px;
        height: 10px;
        border-radius: 50%;
        background: #4a90d9;
        cursor: pointer;}
      .plotsize-slider::-moz-range-thumb {
        width: 10px;
        height: 10px;
        border: none;
        border-radius: 50%;
        background: #4a90d9;
        cursor: pointer;}
      .plotsize-slider::-moz-range-track {
        height: 4px;
        background: #ddd;
        border-radius: 2px;}
      .plotsize-endlabel {
        font-size: 8px;
        font-weight: bold;
        color: #777;
        white-space: nowrap;}
      
    /* layer transparency slider */

      .opacity-picker {
        display: flex;
        align-items: center;
        justify-content: flex-end;
        width: 34px;
        height: 34px;
        border-radius: 50% !important;
        overflow: hidden;
        box-shadow: none !important;}
      .opacity-picker.opacity-expanded {
        width: auto;
        height: auto;
        border-radius: 6px;
        overflow: visible;}
      .opacity-toggle {
        cursor: pointer;
        outline: none;
        font-size: 16px;}
      .opacity-toggle:hover { background-color: #f4f4f4; color: #222; }
      .opacity-expanded .opacity-toggle { display: none; }
      .opacity-expanded .opacity-strip { display: flex; }
      .opacity-strip {
        display: none;
        flex-direction: column;
        justify-content: center;
        background: #fff;
        border-radius: 6px;
        box-shadow: 0 1px 5px rgba(0,0,0,0.4);
        padding: 4px 10px;
        width: 220px;
        height: 52px;
        box-sizing: border-box;
        overflow: hidden;}
      .opacity-label {
        font-size: 11px;
        font-weight: bold;
        color: #555;
        white-space: nowrap;
        margin-bottom: 0;}
            .opacity-slider {
        width: 100%;
        cursor: pointer;
        -webkit-appearance: none;
        appearance: none;
        height: 2px;
        background: #ddd;
        border-radius: 2px;
        outline: none;}
      .opacity-slider::-webkit-slider-thumb {
        -webkit-appearance: none;
        appearance: none;
        width: 10px;
        height: 10px;
        border-radius: 50%;
        background: #4a90d9;
        cursor: pointer;}
      .opacity-slider::-moz-range-thumb {
        width: 10px;
        height: 10px;
        border: none;
        border-radius: 50%;
        background: #4a90d9;
        cursor: pointer;}
      .opacity-slider::-moz-range-track {
        height: 4px;
        background: #ddd;
        border-radius: 2px;}
      .opacity-endlabel-row {
        display: flex;
        justify-content: space-between;
        margin-top: 2px;}
      .opacity-endlabel {
        font-size: 8px;
        font-weight: bold;
        color: #777;
        white-space: nowrap;}
        
      .leaflet-top.leaflet-right .info.legend.soil-legend {
        max-width: 300px !important;
        white-space: nowrap;}
      .leaflet-bottom.leaflet-right .leaflet-control {
        filter: drop-shadow(0 0 2px rgba(255, 255, 255, 1)) 
        drop-shadow(0 0 2px rgba(255, 255, 255, 1)) 
        drop-shadow(0 0 6px rgba(255, 255, 255, 1)) 
        drop-shadow(0 0 12px rgba(255, 255, 255, 1)) 
        drop-shadow(0 0 24px rgba(255, 255, 255, 1));}
    @media (max-height: 880px) and (max-width: 600px) {
      .plotsize-strip {
        position: relative;
        overflow: visible;
        grid-template-columns: 20px 20px;
        grid-template-rows: auto 150px;
        grid-template-areas:
          'label label'
          'slider caps';
        gap: 4px;
        align-items: center;
        justify-items: center;
        width: auto;
        height: auto;
        padding: 10px 6px;}
      .plotsize-expanded .plotsize-strip {display: grid;}
      .plotsize-label {
        grid-area: label;
        writing-mode: horizontal-tb;
        white-space: normal;
        text-align: center;
        margin: 0;}
      .plotsize-slider {
        position: absolute;
        top: 65%;
        left: 20px;
        width: 150px !important;
        transform: translate(-50%, -50%) rotate(-90deg);
        transform-origin: center;
        margin: 0;}
      .plotsize-endlabel-row {
        grid-area: caps;
        flex-direction: column-reverse;
        justify-content: space-between;
        align-items: center;
        height: 150px;
        margin-top: 0;}
      .opacity-strip {
        position: relative;
        overflow: visible;
        grid-template-columns: 20px 20px;
        grid-template-rows: auto 150px;
        grid-template-areas:
          'label label'
          'slider caps';
        gap: 4px;
        align-items: center;
        justify-items: center;
        width: auto;
        height: auto;
        padding: 10px 6px;}
      .opacity-expanded .opacity-strip {display: grid;}
      .opacity-label {
        grid-area: label;
        writing-mode: horizontal-tb;
        white-space: normal;
        text-align: center;
        margin: 0;}
      .opacity-slider {
        position: absolute;
        top: 65%;
        left: 20px;
        width: 150px !important;
        transform: translate(-50%, -50%) rotate(-90deg);
        transform-origin: center;
        margin: 0;}
      .opacity-endlabel-row {
        grid-area: caps;
        flex-direction: column-reverse;
        justify-content: space-between;
        align-items: center;
        height: 150px;
        margin-top: 0;}}
    
    /* no observations toggle */
    
      .zero-toggle-btn {
        margin-top: 8px;
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%27http://www.w3.org/2000/svg%27 viewBox=%270 0 24 24%27 fill=%27none%27 stroke=%27%23555%27 stroke-width=%272%27 stroke-linecap=%27round%27 stroke-linejoin=%27round%27%3E%3Cpath d=%27M1 12s4-7 11-7 11 7 11 7-4 7-11 7-11-7-11-7z%27%3E%3C/path%3E%3Ccircle cx=%2712%27 cy=%2712%27 r=%273%27%3E%3C/circle%3E%3C/svg%3E');
        background-repeat: no-repeat;
        background-position: center;
        background-size: 18px 18px;}
      .zero-toggle-btn.zero-toggle-active {
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%27http://www.w3.org/2000/svg%27 viewBox=%270 0 24 24%27 fill=%27none%27 stroke=%27%23c0392b%27 stroke-width=%272%27 stroke-linecap=%27round%27 stroke-linejoin=%27round%27%3E%3Cpath d=%27M17.94 17.94A10.94 10.94 0 0 1 12 19c-7 0-11-7-11-7a18.5 18.5 0 0 1 5.06-5.94M9.9 4.24A9.12 9.12 0 0 1 12 4c7 0 11 7 11 7a18.5 18.5 0 0 1-2.16 3.19m-6.72-1.07a3 3 0 1 1-4.24-4.24%27%3E%3C/path%3E%3Cline x1=%271%27 y1=%271%27 x2=%2723%27 y2=%2723%27%3E%3C/line%3E%3C/svg%3E');}
   
    /* plot name label toggle */
      .label-toggle-btn {
        margin-top: 8px;
        font-family: Arial, sans-serif;
        font-weight: bold;
        font-size: 13px;
        color: #555;}
      .label-toggle-btn.label-toggle-active {
        color: #2e7d32;}  
        
  /* species list */
    
    /* map plot size and expansion */
    
      #SpListPlotMap {border-radius: 6px; overflow: hidden; border: 1px solid #ddd;}
      
      #SpListPlotMapWrapper {position: relative; z-index: 0;}
      #SpListPlotMapWrapper.expanded {
        position: fixed;
        top: 90px; left: 16px; right: 16px; bottom: 16px;
        z-index: 10850;
        background-color: #ffffff;
        border-radius: 8px;
        box-shadow: 0 4px 24px rgba(0,0,0,0.35);
        padding: 8px;
        box-sizing: border-box;}
      #SpListPlotMapWrapper.expanded #SpListPlotMap {height: 100% !important;}
      #SpListPlotMapOverlay {
        position: fixed;
        top: 0; left: 0; width: 100%; height: 100%;
        background-color: rgba(0,0,0,0.4);
        z-index: 10840;
        display: none;}
      #SpListPlotMapOverlay.active {display: block;}
      
      .spmap-expand-btn {
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%27http://www.w3.org/2000/svg%27 viewBox=%270 0 24 24%27 fill=%27none%27 stroke=%27%23555%27 stroke-width=%272%27 stroke-linecap=%27round%27 stroke-linejoin=%27round%27%3E%3Cpolyline points=%2715 3 21 3 21 9%27%3E%3C/polyline%3E%3Cpolyline points=%279 21 3 21 3 15%27%3E%3C/polyline%3E%3Cline x1=%2721%27 y1=%273%27 x2=%2714%27 y2=%2710%27%3E%3C/line%3E%3Cline x1=%273%27 y1=%2721%27 x2=%2710%27 y2=%2714%27%3E%3C/line%3E%3C/svg%3E');
        background-repeat: no-repeat;
        background-position: center;
        background-size: 16px 16px;}
      .spmap-expand-btn.spmap-expand-active {
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%27http://www.w3.org/2000/svg%27 viewBox=%270 0 24 24%27 fill=%27none%27 stroke=%27%232e7d32%27 stroke-width=%272%27 stroke-linecap=%27round%27 stroke-linejoin=%27round%27%3E%3Cpolyline points=%274 14 10 14 10 20%27%3E%3C/polyline%3E%3Cpolyline points=%2720 10 14 10 14 4%27%3E%3C/polyline%3E%3Cline x1=%2714%27 y1=%2710%27 x2=%2721%27 y2=%273%27%3E%3C/line%3E%3Cline x1=%2710%27 y1=%2714%27 x2=%273%27 y2=%2721%27%3E%3C/line%3E%3C/svg%3E');}
      
    /* map plot icon */

      .leaflet-draw-toolbar a.leaflet-draw-draw-rectangle {
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%27http://www.w3.org/2000/svg%27 viewBox=%270 0 24 24%27%3E%3Crect x=%271%27 y=%272%27 width=%2722%27 height=%2720%27 rx=%271%27 fill=%27none%27 stroke=%27%23333%27 stroke-width=%271.6%27 stroke-dasharray=%273,2%27%3E%3C/rect%3E%3Cpath d=%27M1 2L1 15L4.5 12L7 18.5L9.5 17.3L7 11L11 11Z%27 fill=%27%23333%27 stroke=%27none%27%3E%3C/path%3E%3C/svg%3E') !important;
        background-size: 22px 22px !important;
        background-repeat: no-repeat !important;
        background-position: center !important;}
        
  /* other reactive features to screen sizes */
   
      @media (max-height: 880px) {
        .leaflet-bottom.leaflet-right {z-index: 1000;}
        .leaflet-bottom.leaflet-right {
          display: flex;
          flex-direction: row-reverse;
          align-items: flex-end;
          gap: 4px;}
        .leaflet-bottom.leaflet-right .leaflet-control {
          margin-bottom: 4px;
          margin-right: 4px;}}
        .leaflet-top.leaflet-right {
          max-height: calc(100vh - 100px);
          overflow-y: auto;
          overflow-x: hidden;
          z-index: 1000;}
        .leaflet-top.leaflet-right.corner-raised,
        .leaflet-bottom.leaflet-right.corner-raised {z-index: 2000 !important;}
        .leaflet-top.leaflet-right .info.legend::after {
          content: '-';
          position: absolute;
          top: 6px;
          right: 6px;
          font-size: 15px;
          font-weight: bold;
          color: #555;
          line-height: 1;}
        .leaflet-top.leaflet-right .info.legend.legend-collapsed {
          max-height: 25px;
          overflow: hidden;
          padding-bottom: 5px !important;}
        .leaflet-top.leaflet-right .info.legend.legend-collapsed::after {
          content: '+';}
      @media (max-width: 1024px) {
        .sidebar-col-outer {
          width: 100% !important;
          float: none !important;
          overflow: visible !important;}
        .sidebar-col-outer.collapsed {
          width: 100% !important;
          height: 20px !important;
          min-height: 20px !important;
          padding: 0 !important;}
        .collapsible-main-panel {
          width: 100% !important;
          float: none !important;
          padding-left: 10px !important;
          padding-top: 5px !important;}
        #mapMain {
          display: grid !important;
          grid-template-columns: 100%;
          grid-template-rows: auto minmax(0, 1fr);}
        .map-sidebar {
          position: relative !important;
          grid-row: 1; grid-column: 1;
          top: auto; bottom: auto;
          left: 0 !important;
          width: 100%; max-width: 100%;
          max-height: 0;
          box-shadow: none;
          transition: max-height 0.5s ease !important;}
        .map-sidebar.active {
          max-height: 2000px;
          box-shadow: 0 3px 5px rgba(0,0,0,0.2);}
        #mapContainer,
        #mapOverlayWrap {
          position: relative !important;
          grid-row: 2; grid-column: 1;
          min-height: 0;}
        .map-sidebar-toggle-tab {
          position: relative !important;
          grid-row: 1; grid-column: 1;
          align-self: end; justify-self: center;
          top: auto !important;
          left: auto !important;
          transform: none !important;
          margin-bottom: -22px;
          width: 72px; height: 22px;
          border-radius: 0 0 8px 8px;
          box-shadow: 0 3px 5px rgba(0,0,0,0.2);}
        .map-sidebar-toggle-tab span {
          display: inline-block;
          transform: rotate(-270deg);}
        .sidebar-slide-wrap {
          margin-left: 0 !important;
          max-height: 2000px;
          overflow: hidden;
          transition: max-height 0.5s ease !important;}
        .sidebar-slide-wrap.collapsed {
          margin-left: 0 !important;
          max-height: 0 !important;}
        .sidebar-toggle-tab {
          position: absolute !important;
          top: auto !important;
          bottom: -2px !important;
          left: 50% !important;
          right: auto !important;
          background-color: #7c8f4f;
          color: #ffffff;
          transform: translateX(-50%) !important;
          width: 72px !important;
          height: 22px !important;
          border-radius: 0 0 8px 8px !important;
          box-shadow: 0 3px 5px rgba(0, 0, 0, 0.2) !important;
          z-index: 100 !important;}
        .sidebar-toggle-tab span {
          display: inline-block;
          transform: rotate(-270deg);}
        .report-body.open {
          max-height: 60vh !important;
          overflow-y: auto !important;}}

      @media (hover: none) {
        .leaflet-tooltip:not(.plot-name-label) {
          display: none !important;}
          input, select, textarea, .selectize-input input {
          font-size: 16px !important;}}
  ")),
                       
htmltools::tags$script(htmltools::HTML("
$(document).on('click', '.navbar-collapse.in a:not(.dropdown-toggle)', function () {
  $(this).closest('.navbar-collapse').collapse('hide');
});

$(function(){
  $('.navbar-nav li.dropdown').each(function(){
    var $a = $(this).find('> a.dropdown-toggle');
    var $t = $a.find('[title]');
    var title = $t.attr('title');
    if (title) {
      $(this).attr('title', title);
      $t.attr('title','');
    }
  });
});

$(document).on('show.bs.collapse', function(e) {
  if ($(e.target).hasClass('navbar-collapse')) {
    $('#navbar-overlay').fadeIn(200);
  }
});

$(document).on('hide.bs.collapse', function(e) {
  if ($(e.target).hasClass('navbar-collapse')) {
    $('#navbar-overlay').fadeOut(200);
  }
});

$(document).on('click', '#navbar-overlay', function() {
  $('.navbar-collapse.in').collapse('hide');
  $(this).fadeOut(200);
});

(function () {
  function getSelectize(el) { return el && el.selectize ? el.selectize : null; }

  $(document).on('shiny:bound', function (ev) {
    var $el = $(ev.target);
    if (!$el.is('select') || !$el.hasClass('selectized')) return;
    var sel = getSelectize($el[0]);
    if (!sel) return;
    sel.settings.openOnFocus = false;
    var $control = $el.next('.selectize-control').find('.selectize-input');
    if (!$el.prop('multiple')) $control.find('input').attr('inputmode', 'none');

    $control.on('touchstart.selectizeToggle', function (e) {
    if ($(e.target).closest('.remove').length) return;
  e.preventDefault();
});

$control.on('pointerdown.selectizeToggle', function (e) {
  if ($(e.target).is('input, textarea')) return;
  if ($(e.target).closest('.remove').length) return;
  e.preventDefault();
  e.stopImmediatePropagation();
  if (sel.isOpen) { sel.close(); sel.blur(); }
  else { sel.open(); sel.focus(); }
});

$control.on('click.selectizeToggle', function (e) {
  e.preventDefault();
  e.stopPropagation();
});

$control.on('mousedown.selectizeToggle touchend.selectizeToggle', function (e) {
  e.stopPropagation();
});

sel.on('item_select', function () { sel.close(); sel.blur(); });
    sel.on('dropdown_open', function() {
      $el.closest('.sidebar-col-outer').css('overflow', 'visible');
      $el.closest('.sidebar-slide-wrap').css('overflow', 'visible');
      $el.closest('.well').css('overflow', 'visible');
    });

    sel.on('dropdown_close', function() {
      sel.blur();
      window.lastSelectizeCloseTime = Date.now();
      $el.closest('.sidebar-col-outer').css('overflow', '');
      $el.closest('.sidebar-slide-wrap').css('overflow', '');
      $el.closest('.well').css('overflow', '');
    });
  });

  $(document).on('pointerdown.selectizeOutside', function (e) {
    var $t = $(e.target);
    if ($t.closest('.selectize-control').length) return;
    if ($t.closest('.selectize-dropdown').length) return;
    $('.selectized').each(function () {
      var sel = getSelectize(this);
      if (sel && sel.isOpen) sel.close();
    });
  });
})();

$(document).on('click', '.report-header', function() {
  var $body = $(this).next('.report-body');
  var $caret = $(this).find('.report-caret');
  $body.toggleClass('open');
  $caret.toggleClass('open');
});
")),

htmltools::tags$script(htmltools::HTML("
$(document).on('click', '.info-icon-btn, .options-toggle-btn', function() {
  var targetId = $(this).data('target');
  var $box = $('#' + targetId + 'Box');
  $('#' + targetId + 'Overlay').addClass('active');
  $box.addClass('active');
  $box.find('.about-tab-btn').removeClass('active').first().addClass('active');
  $box.find('.about-tab-panel').removeClass('active').first().addClass('active');
});

$(document).on('click', '.info-popup-close, .info-popup-overlay', function(e) {
  if ($('.info-popup-box .selectize-control.dropdown-active').length > 0) return;
  if (Date.now() - (window.lastSelectizeCloseTime || 0) < 300) return;
  $('.info-popup-overlay').removeClass('active');
  $('.info-popup-box').removeClass('active');
});

$(document).on('click', '.info-popup-box', function(e) {
  e.stopPropagation();
});

$(document).on('click', '.about-tab-btn', function(e) {
  e.stopPropagation();
  var $box = $(this).closest('.info-popup-box');
  var target = $(this).data('about-tab');
  $box.find('.about-tab-btn').removeClass('active');
  $(this).addClass('active');
  $box.find('.about-tab-panel').removeClass('active');
  $box.find('[data-about-panel=\"' + target + '\"]').addClass('active');
});
")),

htmltools::tags$script(htmltools::HTML("
$(document).on('click', '.leaflet-top.leaflet-right .info.legend', function() {
  var $corner = $(this).closest('.leaflet-top.leaflet-right');
  if ($corner.data('justRaised')) {
    $corner.removeData('justRaised');
    return;
  }
  $(this).toggleClass('legend-collapsed');
});
")),

htmltools::tags$script(htmltools::HTML("
$(document).on('mousedown touchstart', '.leaflet-top.leaflet-right, .leaflet-bottom.leaflet-right', function() {
  var wasRaised = $(this).hasClass('corner-raised');
  $('.leaflet-top.leaflet-right, .leaflet-bottom.leaflet-right').removeClass('corner-raised');
  $(this).addClass('corner-raised');
  if (!wasRaised) {
    $(this).data('justRaised', true);
  }
});
")),

htmltools::tags$script(htmltools::HTML("
Shiny.addCustomMessageHandler('resetMapLayers', function(msg) {
  var map = window.vegMap;
  if (!map) return;

  $('.leaflet-control-layers-selector').each(function() {
    var label = $(this).closest('label').text().trim();
    if (label === 'None' && !this.checked) {
      this.click();
    }
  });

  var allBaseLayers = ['Map', 'Imagery', 'Light', 'Slate'];
  allBaseLayers.forEach(function(name) {
    if (name === 'Map') {
      if (!map.hasLayer(map.baseTileLayers[name])) map.addLayer(map.baseTileLayers[name]);
    } else {
      if (map.hasLayer(map.baseTileLayers[name])) map.removeLayer(map.baseTileLayers[name]);
    }
  });
  $('.gmaps-swatch').removeClass('active');
  $('.gmaps-swatch[data-layer=\"Map\"]').addClass('active');
  var toggleIconUrl = $('.gmaps-swatch[data-layer=\"Imagery\"]').css('background-image');
  $('.gmaps-toggle').css('background-image', toggleIconUrl);
});
")),

htmltools::tags$script(htmltools::HTML("
function closeAllMapPopups() {
  var map = window.vegMap;
  if (!map) return;
  var popups = [];
  map.eachLayer(function(l) { if (l instanceof L.Popup) popups.push(l); });
  popups.forEach(function(p) { map.removeLayer(p); });
}

$(document).on('click', function(e) {
  var $t = $(e.target);
  if ($t.closest('.leaflet-popup-close-button').length) {
    e.preventDefault();
    closeAllMapPopups();
    return;
  }
  if ($t.closest('.leaflet-popup').length) return;
  if ($t.closest('[class*=\"dataLayer\"]').length) return;
  if (!$t.closest('#mapMain').length) return;
  closeAllMapPopups();
});
")),
                       
htmltools::tags$script(htmltools::HTML("
function lockToggleTabPosition($sidebarOuter, $toggleTab) {
  if ($(window).width() <= 1024) {
    $toggleTab.css({ top: '', left: '', right: '', transform: '' });
    return;
  }
  var $wrap = $sidebarOuter.find('.sidebar-slide-wrap');
  if ($wrap.hasClass('collapsed')) {
    $toggleTab.css({ left: '', right: '' });
    return;
  }
  var $wells = $wrap.find('.well:visible');
  var tabH = $toggleTab.outerHeight();
  if (!$wells.length || !tabH) return;
  var first = $wells[0], last = $wells[$wells.length - 1];
  var top = $wrap[0].offsetTop + first.offsetTop;
  var bottom = $wrap[0].offsetTop + last.offsetTop + last.offsetHeight;
  var padL = parseFloat($sidebarOuter.css('padding-left')) || 0;
  $toggleTab.css({
    top: ((top + bottom - tabH) / 2) + 'px',
    left: (padL + first.offsetLeft + first.offsetWidth - 1) + 'px',
    right: 'auto',
    transform: 'none'
  });
}

$(document).on('shiny:connected', function() {
  ['dens', 'ts', 'iv', 'sp'].forEach(function(panelId) {
    var sidebarOuterId = (panelId === 'sp') ? 'SpeciesControls' : (panelId + 'Sidebar');
    var $sidebarOuter = $('#' + sidebarOuterId);
    var $toggleTab = $('#toggle_' + panelId);
    var wrap = document.getElementById(panelId + 'SlideWrap');
    if ($sidebarOuter.length && $toggleTab.length && wrap && window.ResizeObserver) {
      new ResizeObserver(function() {
        lockToggleTabPosition($sidebarOuter, $toggleTab);
      }).observe(wrap);
    }
  });
});

['dens', 'ts', 'iv', 'sp'].forEach(function(panelId) {
  $(document).on('click', '#toggle_' + panelId, function() {
    var sidebarOuterId = (panelId === 'sp') ? 'SpeciesControls' : (panelId + 'Sidebar');
    var wrapId = (panelId === 'sp') ? 'spSlideWrap' : (panelId + 'SlideWrap');

    var $sidebarOuter = $('#' + sidebarOuterId);
    var $wrap = $('#' + wrapId);
    var $main = $('#' + panelId + 'Main');
    var $toggleTab = $('#toggle_' + panelId);
    var $chevron = $toggleTab.find('span');
    var isMobile = $(window).width() <= 1024;
    if (!isMobile && !$wrap.hasClass('collapsed')) lockToggleTabPosition($sidebarOuter, $toggleTab);

    if ($wrap.hasClass('collapsed')) {
      $wrap.removeClass('collapsed');
      $sidebarOuter.removeClass('collapsed');
      if (!isMobile) $main.removeClass('main-full-width');
      $chevron.text('\u00ab');
      $toggleTab.attr('title', 'Close data control panel');
      if (!isMobile) {
        setTimeout(function() {
          $sidebarOuter.find('input.js-range-slider').each(function() {
            var inst = $(this).data('ionRangeSlider');
            if (inst) inst.update();
          });
        }, 120);
      }
    } else {
      $wrap.addClass('collapsed');
      lockToggleTabPosition($sidebarOuter, $toggleTab);
      $chevron.text('\u00bb');
      $toggleTab.attr('title', 'Open data control panel');
      if (!isMobile) {
        $sidebarOuter.addClass('collapsed');
        setTimeout(function() { $main.addClass('main-full-width'); }, 500);
      } else {
        setTimeout(function() { $sidebarOuter.addClass('collapsed'); }, 500);
      }
    }

    setTimeout(function() {
      $('.plotly').each(function() {
        if (typeof Plotly !== 'undefined') Plotly.Plots.resize(this);
      });
      $main.find('table.dataTable').each(function() {
        if ($.fn.dataTable && $.fn.dataTable.isDataTable(this)) {
          $(this).DataTable().columns.adjust();
        }
      });
      var spMapWidget = window.HTMLWidgets && HTMLWidgets.find('#SpListPlotMap');
      if (spMapWidget && spMapWidget.getMap) { spMapWidget.getMap().invalidateSize(); }
      $(window).trigger('resize');
    }, 320);
  });
});

$(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', function() {  var $parentUl = $(this).closest('ul');
  if ($parentUl.hasClass('navbar-nav')) {
    var isMobile = $(window).width() <= 1024;
    $('.sidebar-slide-wrap.collapsed').removeClass('collapsed');
    $('.sidebar-col-outer.collapsed').removeClass('collapsed');
    if (!isMobile) $('.main-full-width').removeClass('main-full-width');
    $('.sidebar-toggle-tab span').text('\u00ab');
    $('.sidebar-toggle-tab').attr('title', 'Close data control panel');
    setTimeout(function() {
      var spMapWidget = window.HTMLWidgets && HTMLWidgets.find('#SpListPlotMap');
      if (spMapWidget && spMapWidget.getMap) { spMapWidget.getMap().invalidateSize(); }
    }, 350);
  }
});
")),

htmltools::tags$script(htmltools::HTML("
$(document).ready(function() {
  $('body').append('<div id=\"navbar-overlay\" style=\"display:none; position:fixed; top:0; left:0; width:100%; height:100%; background:rgba(0,0,0,0.35); z-index:1998;\"></div>');
});
function syncMapTab() {
  var open = $('#mapFiltersSidebar').hasClass('active');
  $('#toggle_map').attr('title', open ? 'Close data control panel' : 'Open data control panel')
                                    .find('span').text(open ? '\\u00ab' : '\\u00bb');
  clearTimeout(window._mapRsz);
    window._mapRsz = setTimeout(function() { if (window.vegMap) window.vegMap.invalidateSize(); }, $(window).width() <= 1024 ? 520 : 320);
}
$(document).on('click', '.map-sidebar-overlay', function() {
  $('.map-sidebar, .map-sidebar-overlay').removeClass('active');
  syncMapTab();
});
$(document).on('click', '#toggle_map', function() {
  var open = $('#mapFiltersSidebar').hasClass('active');
    $('#mapFiltersSidebar').toggleClass('active', !open);
  syncMapTab();
});
$(document).on('click', '.map-sidebar', function(e) { e.stopPropagation(); });
 
")),

htmltools::tags$script(htmltools::HTML("
$(document).on('shiny:connected', function() {
  var isMobile = $(window).width() <= 1024;
  if (!isMobile) {$('#mapFiltersSidebar').addClass('active');}
  syncMapTab();
});
")),
                       
htmltools::tags$script(htmltools::HTML("
function reportW() { Shiny.setInputValue('screenW', document.documentElement.clientWidth, {priority: 'event'}); }
$(document).on('shiny:connected', reportW);
$(window).on('resize', function() { clearTimeout(window._wT); window._wT = setTimeout(reportW, 200); });
")),

htmltools::tags$script(htmltools::HTML("
Shiny.addCustomMessageHandler('toggleSliderDisable', function(msg) {
  msg.ids.forEach(function(id) {
    var $el = $('#' + id);
    var inst = $el.data('ionRangeSlider');
    if (inst) {
      inst.update({ disable: msg.disable });
    }
  });
});
")),

htmltools::tags$script(htmltools::HTML("
$(document).on('shiny:bound', function(ev) {
  if (ev.target.id !== 'tsYears') return;
  var inst = $(ev.target).data('ionRangeSlider');
  if (inst) inst.update({ min_interval: 1 });
});
")),

htmltools::tags$script(htmltools::HTML("
function trackContainerWidth(id) {
  var el = document.getElementById(id);
  if (!el || !window.ResizeObserver) return;
  var ro = new ResizeObserver(function(entries) {
    for (var entry of entries) {
      Shiny.setInputValue(id + '_width', Math.round(entry.contentRect.width), {priority: 'event'});
    }
  });
  ro.observe(el);
}
$(document).on('shiny:connected', function() {
  trackContainerWidth('densPlotContainer');
  trackContainerWidth('tsPlotContainer');
  trackContainerWidth('ivPlotContainer');
});
")),

htmltools::tags$script(htmltools::HTML("
$(document).on('change', '#tsYears', function() {
  var v = String($(this).val()).split(';').map(Number);
  var el = document.getElementById('tsPlot');
  if (!el || !el.data || v.length !== 2 || v[1] <= v[0]) return;
  Plotly.relayout(el, {'xaxis.range': v});
});
")),

htmltools::tags$script(htmltools::HTML("
window.toggleSpMapExpand = function() {
  var $wrap = $('#SpListPlotMapWrapper');
  var $overlay = $('#SpListPlotMapOverlay');
  var expanding = !$wrap.hasClass('expanded');
  $wrap.toggleClass('expanded');
  $overlay.toggleClass('active');
  var btn = document.querySelector('.spmap-expand-btn');
  if (btn) {
    btn.title = expanding ? 'Collapse map' : 'Expand map';
    btn.classList.toggle('spmap-expand-active', expanding);
  }
  setTimeout(function() {
    var widget = window.HTMLWidgets && HTMLWidgets.find('#SpListPlotMap');
    if (widget && widget.getMap) { widget.getMap().invalidateSize(); }
  }, 320);
};

$(document).on('click', '#SpListPlotMapOverlay', function() {
  if ($('#SpListPlotMapWrapper').hasClass('expanded')) window.toggleSpMapExpand();
});
")),
                       
htmltools::includeHTML("www/google-analytics.html")
  ),
  
  ######################################### Map Panel ####################################################################
  
shiny::tabPanel(htmltools::tags$div(title="Map the data", "Map"), value = "Map", style="padding: 0",
                shinyjs::useShinyjs(),
                
                htmltools::tags$div(id = "mapMain", style = "position: relative; width: 100%; padding: 0; margin: 0;",
                  
                  # sidebar filters
                  htmltools::tags$div(id = "mapFiltersOverlay", class = "map-sidebar-overlay"),
                  htmltools::tags$div(id = "mapFiltersSidebar", class = "map-sidebar",
                    htmltools::tags$div(id = "mapSlideWrap", class = "map-sidebar-scroll",
                      htmltools::div(id="MapControlPanel", class="panel panel-default well controls",
                                     shiny::h4("Map Controls", class="panel-heading"),
                                     htmltools::tags$div(title = "Showing every monitoring plot in the network. Change the inputs below to view the filtered data", shiny::uiOutput("mapModeIndicator")),
                                     shiny::hr(),
                                     htmltools::tags$div(class = "req-note", htmltools::tags$span("*", style = "color:red; font-weight:bold;"),"Required field"),
                                     htmltools::tags$div(title="Park determines plots and species shown in Map Controls and on map", shiny::uiOutput("MapParkControl")),
                                     htmltools::tags$div(title="Each plot is visited once in every 4-year cycle", shiny::uiOutput("MapCycleControl")),
                                     htmltools::tags$div(title="Plant type determines species shown in other controls", 
                                                         shiny::selectizeInput(inputId="MapGroup", label="Type of plant:", choices=PLANTTYPES, selected = "", 
                                                                               options = base::list(placeholder = "Select a plant type", onInitialize = base::I('function() { this.setValue(""); }')))),
                                     htmltools::tags$div(title="Select a species of plants to map", shiny::uiOutput("MapSpeciesControl")),
                                     htmltools::tags$div(title="Uncheck for Latin (scientific) names", shiny::checkboxInput(inputId="mapCommon", label="Display common names?", value=TRUE )),
                                     htmltools::tags$div(title="Filter by living, dead, or all trees", shiny::selectizeInput(inputId="TreeStatus", label="Alive or Dead",
                                                                                                            choices=base::c("All"='all', "Alive"='alive',"Dead" = 'snag'), selected = "alive",
                                                                                                            options = base::list(placeholder = "Select a tree status"))),
                                     htmltools::tags$div(title="Select the data measurement to map",shiny::uiOutput("PlantValueControl"))))),
                  htmltools::tags$div(
                    id = "toggle_map",
                    class = "map-sidebar-toggle-tab",
                    title = "Open data control panel",
                    htmltools::tags$span("\u00bb")),                  
              
                  
                  # map
                  #### The Map, full width/height ####
                  htmltools::div(id = "mapContainer", leaflet::leafletOutput("VegMap", height="100%"), style="position:absolute; top:0; left:0; right:0; bottom:0;"),
                  htmltools::tags$div(id = "mapOverlayWrap", style = "position: absolute; top: 0; left: 0; right: 0; bottom: 0; display: flex; align-items: center; justify-content: center;pointer-events: none; z-index: 9989;",
                    shiny::uiOutput("incompleteInputWarning"),
                    htmltools::tags$div(style = "position: absolute; top: 0; left: 0; right: 0; bottom: 0; display: flex; align-items: flex-end; justify-content: center; padding-bottom: clamp(20px, 4vh, 40px);
                                                padding-left: clamp(100px, 20vw, 360px); padding-right: clamp(90px, 15vw, 150px); box-sizing: border-box; pointer-events: none; z-index: 9989;",
                                        htmltools::tags$div(style = "pointer-events: auto; max-width: min(600px, 100%);", 
                                                            # shiny::uiOutput("customMapNotification")
                                                            )))),
                htmltools::tags$div(id = "mapInfoOverlay", class = "info-popup-overlay"),
                htmltools::tags$div(id = "mapInfoBox", class = "info-popup-box",
                                    htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                                    htmltools::includeHTML("www/AboutMap.html"),
                                    htmltools::includeHTML("www/AboutShared.html"))
),  ## end of map page

######################################## Graphs Panel ##########################################################

#############  densplot() based plots
shiny::tabPanel(
  htmltools::tags$div(title="Graph abundance, basal area, percent cover, etc","Data by Park and Species"),
  shiny::fluidRow(
    shiny::column(
      width = 3,
      id = "densSidebar",
      class = "sidebar-col-outer",
      htmltools::tags$div(
        id = "densSlideWrap",
        class = "sidebar-slide-wrap",
        shiny::wellPanel(
          class = "panel panel-default controls",
          shiny::h4("Data:", class = "panel-heading"),
          shiny::actionButton(inputId = "densResetData", label = "\u21ba Reset Data", class = "btn btn-default btn-block", style = "margin-bottom: 10px;"),
          htmltools::tags$div(class = "req-note", htmltools::tags$span("*", style = "color:red; font-weight:bold;"),"Required field"),
          htmltools::tags$div(title = "Park determines the species shown in figures and other controls", shiny::uiOutput(outputId = "densParkControl")),
          htmltools::tags$div(title = "Each plot is visited once in every 4-year cycle", shiny::uiOutput("densCycleControl")),
          htmltools::tags$div(title = "Plant type determines species shown in other controls", shiny::selectizeInput(inputId = "densGroup", label = "Type of plant:", choices = PLANTTYPES)),
          htmltools::tags$div(title = "Uncheck for Latin (scientific) names", shiny::checkboxInput(inputId = "densCommon", label = "Display common names?", value = TRUE)),
          htmltools::tags$div(title = "Check to show summary statistics on figure", shiny::checkboxInput(inputId = "plotlyText", label = "Display summary statistics?", value = FALSE)),
          htmltools::tags$div(title = "Graph the most common species, least common species, species you select, or all species observed",
                              shiny::radioButtons(
                                inputId = "densSpeciesType",
                                label = "Which species?",
                                choices = base::c("Most common species" = "Common", "Least common species" = "Least", "All species combined" = "All", "Pick individual species" = "Pick"),
                                inline = FALSE)),
          shiny::uiOutput(outputId = "densSpeciesControl"),
          htmltools::tags$div(title = "Select the measurement to display on the y-axis",shiny::uiOutput(outputId = "densValControl")),
          shiny::conditionalPanel(
            condition = "input.densPanel=='Graph'",
            shiny::hr(),
            shiny::actionButton(inputId = "densGraphButton", label = "Display Options", class = "btn btn-primary btn-block action-button options-toggle-btn", `data-target` = "densOptions")),
          shiny::conditionalPanel(
            condition = "input.densPanel=='Table'",
            shiny::hr(),
            shiny::downloadButton(outputId = "densTableDownload", label = "Save Table (.csv)", class = "btn btn-primary btn-block"))),
        shiny::conditionalPanel(
          condition = "input.densPanel!='About'",
          shiny::wellPanel(
            class = "panel panel-default controls",
            shiny::h4("Comparison Data:", class = "panel-heading"),
            htmltools::tags$div(
              title = "Compare the base data with a different park, growth stage, or time period",
              shiny::radioButtons(
                inputId = "CompareType",
                label = "Compare to another:",
                choices = if (CYCLES_BY_PARK) base::c("None", "Park", "Growth Stage") else base::c("None", "Park", "Growth Stage", "Time"),
                selected = "None",
                inline = TRUE)),
            shiny::uiOutput(outputId = "CompareSelect")))),
      htmltools::tags$div(
        id = "toggle_dens",
        class = "sidebar-toggle-tab",
        title = "Close data control panel",
        htmltools::tags$span("\u00ab"))),
    shiny::column(
      width = 9,
      id = "densMain",
      class = "collapsible-main-panel",
      style = "position: relative;",
      htmltools::tags$div(class = "info-icon-btn", `data-target` = "densInfo",   title = "About this page", "?"),
      htmltools::tags$div(id = "densInfoOverlay", class = "info-popup-overlay"),
      htmltools::tags$div(id = "densInfoBox", class = "info-popup-box",
                          htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                          htmltools::includeHTML("www/DensPlot.html"),
                          htmltools::includeHTML("www/AboutShared.html")),
      shiny::tabsetPanel(
        id = "densPanel",
        type = "pills",
        shiny::tabPanel(
          title = htmltools::tags$div(title = "Graph the data", "Graph"),
          value = "Graph",
          htmltools::tags$div(
            id = "densPlotContainer",
            title = "Graph of Mean and 95% Confidence Interval",
            shiny::br(),
            shiny::uiOutput("densReportGraph"),
            shiny::uiOutput("densMissingWarningGraph"),
            shiny::uiOutput("densOnePlotWarningGraph"),
            shiny::conditionalPanel(
              condition = "input.densPark == null || input.densPark == '' || (input.densSpeciesType == 'Pick' && (input.densSpecies == null || input.densSpecies.length == 0))",
              htmltools::tags$div(
                style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                htmltools::tags$p("There are no results for this combination of choices. Please select a park, species, or plant type."),
                shiny::uiOutput("densGraphImage"))),
            shiny::conditionalPanel(
              condition = "!(input.densPark == null || input.densPark == '' || (input.densSpeciesType == 'Pick' && (input.densSpecies == null || input.densSpecies.length == 0)))",
              plotly::plotlyOutput(outputId = "DensPlotly", height = "auto")),
            shiny::uiOutput("DensLimitWarning")),
          htmltools::tags$div(id = "densOptionsOverlay", class = "info-popup-overlay"),
          htmltools::tags$div(id = "densOptionsBox", class = "info-popup-box",
                              htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                              htmltools::tags$div(
                                style = "display: flex; flex-wrap: wrap; align-items: center; justify-content: flex-start; gap: 12px; margin-bottom: 10px;",
                                shiny::h4("Display Options", style = "margin: 0;"),
                                shiny::actionButton(inputId = "densResetDisplay", label = "\u21ba Reset Display Options",
                                                    class = "btn btn-default btn-sm")),
                              shiny::flowLayout(
                                cellArgs = base::list(style = "width: 160px"),
                                shiny::selectizeInput("densBaseColor", "Bar Color (Base Data):", choices = COLORNAMES, selected = "blue", width = 150),
                                shiny::tags$div(
                                  shiny::selectizeInput("densCompareColor", "Bar Color (Comparison Data):", choices = COLORNAMES, selected = "red", width = 150),
                                  shiny::uiOutput("densCompareColorNotice")),
                                shiny::sliderInput("densErrorThickness", "Error Bar Thickness", min = 0.5, max = 5, value = 1.5, step = 0.5, width = 150),
                                shiny::tags$div(
                                  shiny::sliderInput("densFontSize", "Font Size", min = 6, max = 18, value = 12, step = 2, width = 150),
                                  shiny::uiOutput("densFontSizeNotice"))))),
        shiny::tabPanel(
          htmltools::tags$div(title = "See all data in a table", "Data table"),
          value = "Table",
          htmltools::tags$div(style = "padding: 5px",
            style = "padding: 5px",
            shiny::br(),
            shiny::uiOutput("densReportTable"),
            shiny::h3(shiny::textOutput("densTableTitle")),
            shiny::hr(),
            shiny::uiOutput("densMissingWarningTable"),
            shiny::uiOutput("densOnePlotWarningTable"),
            shiny::conditionalPanel(
              condition = "input.densPark == null || input.densPark == '' || (input.densSpeciesType == 'Pick' && (input.densSpecies == null || input.densSpecies.length == 0))",
              htmltools::tags$div(
                style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                htmltools::tags$p("There are no results for this combination of choices. Please select a park, species, or plant type."),
                shiny::uiOutput("densTableImage"))),
            shiny::conditionalPanel(
              condition = "!(input.densPark == null || input.densPark == '' || (input.densSpeciesType == 'Pick' && (input.densSpecies == null || input.densSpecies.length == 0)))",
              DT::dataTableOutput("densTable")))))))
), # end of dens()

###############Time Series Plot
shiny::tabPanel(
  htmltools::tags$div(title="Graph data across years", "Data Trends Over Time"),
  shiny::fluidRow(
    
    # side Panel
    shiny::column(
      width = 3,
      id = "tsSidebar",
      class = "sidebar-col-outer",
      htmltools::tags$div(
        id = "tsSlideWrap",
        class = "sidebar-slide-wrap",
        shiny::wellPanel(class="panel panel-default controls", shiny::h4("Data:", class="panel-heading"),
                         shiny::actionButton(inputId = "tsResetData", label = "\u21ba Reset Data", class = "btn btn-default btn-block", style = "margin-bottom: 10px;"),
                         htmltools::tags$div(class = "req-note", htmltools::tags$span("*", style = "color:red; font-weight:bold;"),"Required field"),
                         htmltools::tags$div(title="Park determines the species shown in figures and other controls", shiny::uiOutput(outputId="tsParkControl")),
                         htmltools::tags$div(title="Plant type determines species shown in other controls", shiny::selectizeInput(inputId="tsGroup", label="Type of plant:", choices=PLANTTYPES)),
                         htmltools::tags$div(title="Uncheck for Latin (scientific) names", shiny::checkboxInput(inputId="tsCommon", label="Display common names?", value=TRUE)),
                         htmltools::tags$div(title="Check to show confidence interval ribbons on figure", shiny::checkboxInput(inputId = "tsShowCI", label = "Show 95% confidence intervals", value = TRUE)),
                         htmltools::tags$div(title="Graph the most common species, least common species, species you select, or all species observed", 
                                             shiny::radioButtons(inputId="tsSpeciesType", label="Which species?", 
                                                                 choices=base::c("Most common species"="Common", "Least common species"="Least", "All species combined"="All", "Pick individual species"="Pick"), inline=FALSE)),
                         shiny::uiOutput(outputId="tsSpeciesControl"),
                         htmltools::tags$div(title="Select the measurement to display on the y-axis", shiny::uiOutput(outputId="tsValControl")),
                         #htmltools::tags$div(title = "Pull sliders on either end to adjust the time periods", shiny::uiOutput(outputId = "tsCycleControl")),
                         htmltools::tags$div(title = "Pull sliders on either end to adjust the year range shown", shiny::uiOutput(outputId = "tsYearControl")),
                         shiny::conditionalPanel(condition="input.tsPanel=='Graph'", shiny::hr(), shiny::actionButton(inputId="tsGraphButton", label="Display Options", class="btn btn-primary btn-block action-button options-toggle-btn", `data-target` = "tsOptions")),
                         shiny::conditionalPanel(condition="input.tsPanel=='Table'", shiny::hr(),
                                                 title="Sort data table by species or by year", shiny::radioButtons(inputId = "tsTableOrder", label = "Order table by:", 
                                                                     choices = base::c("Species" = "species", "Year" = "cycle"),
                                                                     selected = "species", inline = TRUE),
                                                 shiny::downloadButton(outputId="tsTableDownload", label="Save Table (.csv)", class="btn btn-primary btn-block")))),
      htmltools::tags$div(
        id = "toggle_ts",
        class = "sidebar-toggle-tab",
        title = "Close data control panel",
        htmltools::tags$span("\u00ab"))
    ), # close side column
    
    # main Panel
    shiny::column(9, id = "tsMain", class = "collapsible-main-panel", style = "position: relative;",
                  htmltools::tags$div(class = "info-icon-btn", `data-target` = "tsInfo", title = "About this page", "?"),
                  htmltools::tags$div(id = "tsInfoOverlay", class = "info-popup-overlay"),
                  htmltools::tags$div(id = "tsInfoBox", class = "info-popup-box",
                                      htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                                      htmltools::includeHTML("www/AboutTS.html"),
                                      htmltools::includeHTML("www/AboutShared.html")),
                  shiny::tabsetPanel(id="tsPanel", type="pills",
                                     
                                     # graph tab
                                     shiny::tabPanel(title=htmltools::tags$div(title="Graph the data", "Graph"), value="Graph",
                                                     htmltools::tags$div(id="tsPlotContainer", title="Time series of mean and 95% confidence interval by year",
                                                                         shiny::br(),
                                                                         shiny::uiOutput("tsReport"),
                                                                         shiny::uiOutput("tsMissingWarning"),
                                                                         shiny::uiOutput("tsSinglePlotWarning"),
                                                                         shiny::conditionalPanel(
                                                                           condition = "input.tsPark == null || input.tsPark == '' || (input.tsSpeciesType == 'Pick' && (input.tsSpecies == null || input.tsSpecies.length == 0))",
                                                                           htmltools::tags$div(
                                                                             style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                                                                             htmltools::tags$p("There are no results for this combination of choices. Please select a park, species, or plant type."),
                                                                             shiny::uiOutput("tsGraphImage"))),
                                                                         shiny::conditionalPanel(
                                                                           condition = "!(input.tsPark == null || input.tsPark == '' || (input.tsSpeciesType == 'Pick' && (input.tsSpecies == null || input.tsSpecies.length == 0)))",
                                                                           plotly::plotlyOutput(outputId="tsPlot", height="auto")),
                                                                         shiny::uiOutput("TSLimitWarning")),

                                                     # floating display options panel
                                                     htmltools::tags$div(id = "tsOptionsOverlay", class = "info-popup-overlay"),
                                                     htmltools::tags$div(id = "tsOptionsBox", class = "info-popup-box",
                                                                         htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                                                                         htmltools::tags$div(
                                                                           style = "display: flex; flex-wrap: wrap; align-items: center; justify-content: flex-start; gap: 12px; margin-bottom: 10px;",
                                                                           shiny::h4("Display Options", style = "margin: 0;"),
                                                                           shiny::actionButton(inputId = "tsResetDisplay", label = "\u21ba Reset Display Options",
                                                                                               class = "btn btn-default btn-sm")),
                                                                         shiny::flowLayout(cellArgs=base::list(style="width: 160px"),
                                                                                           shiny::sliderInput("tsLineThickness", "Line Thickness", min=0.5, max=5, value=1.5, step=0.5, width=150),
                                                                                           shiny::tags$div(
                                                                                             shiny::sliderInput("tsFontSize", "Font Size", min=6, max=18, value=12, step=2, width=150),
                                                                                             shiny::uiOutput("tsFontSizeNotice")),
                                                                                           shiny::sliderInput("tsRibbonOpacity", "CI Ribbon Opacity", min=0.1, max=0.5, value=0.2, step=0.05, width=150),
                                                                                           shiny::selectizeInput("tsColorPalette", "Color Palette:",
                                                                                                                 choices=base::c("Bright" = "set1",
                                                                                                                                 "Pastel" = "set2",
                                                                                                                                 "Dark" = "dark2",
                                                                                                                                 "Paired" = "paired"),
                                                                                                                 selected = "set1", width=150)))
                                     ), # close graph tabPanel
                                     
                                     # table tab
                                     shiny::tabPanel(title = htmltools::tags$div("Data table"), value = "Table",
                                                     htmltools::tags$div(style = "padding: 5px",
                                                                         shiny::br(),
                                                                         shiny::uiOutput("tsReportTable"),
                                                                         shiny::h3(shiny::textOutput("tsTableTitle")),
                                                                         shiny::hr(),
                                                                         shiny::uiOutput("tsMissingWarningTable"),
                                                                         shiny::uiOutput("tsSinglePlotWarningTable"),
                                                                         shiny::conditionalPanel(
                                                                           condition = "input.tsPark == null || input.tsPark == '' || (input.tsSpeciesType == 'Pick' && (input.tsSpecies == null || input.tsSpecies.length == 0))",
                                                                           htmltools::tags$div(
                                                                             style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                                                                             htmltools::tags$p("There are no results for this combination of choices. Please select a park, species, or plant type."),
                                                                             shiny::uiOutput("tsTableImage"))),
                                                                         shiny::conditionalPanel(
                                                                           condition = "!(input.tsPark == null || input.tsPark == '' || (input.tsSpeciesType == 'Pick' && (input.tsSpecies == null || input.tsSpecies.length == 0)))",
                                                                           DT::dataTableOutput("tsTable"))))
                                     
                  ) # close tabsetpanel
    ) # close main column
  ) # close fluidrow
), # close ts

###############IV Plots
shiny::tabPanel(htmltools::tags$div(title="Graph Importance Values", "Importance Values (IV)"),
                shiny::fluidRow(
                  shiny::column(
                    width = 3,
                    id = "ivSidebar",
                    class = "sidebar-col-outer",
                    htmltools::tags$div(
                      id = "ivSlideWrap",
                      class = "sidebar-slide-wrap",
                      shiny::wellPanel(class="panel panel-default controls",
                                       shiny::h4("Data:", class="panel-heading"),
                                       shiny::actionButton(inputId = "IVResetData", label = "\u21ba Reset Data", class = "btn btn-default btn-block", style = "margin-bottom: 10px;"),
                                       htmltools::tags$div(class = "req-note", htmltools::tags$span("*", style = "color:red; font-weight:bold;"),"Required field"),
                                       htmltools::tags$div(title="Park determines the species shown in figures and other controls",shiny::uiOutput("IVParkControl")),
                                       htmltools::tags$div(title="Each plot is visited once in every 4-year cycle", shiny::uiOutput("IVCycleControl")),
                                       htmltools::tags$div(title="Plant type determines species shown in other controls", shiny::selectizeInput(inputId="IVGroup", label="Type of plant:",choices=IVPLANTTYPES)),
                                       htmltools::tags$div(title="Uncheck for Latin (scientific) names", shiny::checkboxInput(inputId="IVCommon", label="Display common names?", value=TRUE)),
                                       htmltools::tags$div(title="Check to show IVs on figure", shiny::checkboxInput(inputId="IVPlotlyText", label="Display importance values?", value=FALSE)),
                                       htmltools::tags$div(title="Check to show density, size, and disbribution components on figure", shiny::checkboxInput(inputId="IVPart", label="Display components of the importance value?", value=FALSE)),
                                       htmltools::tags$div(title="Graph the species with the greatest IV, lowet IV, or species you select", 
                                                           shiny::radioButtons(inputId="IVSpeciesType", label="Which species?", 
                                                                               choices=base::c("Greatest IV species"="Common", "Smallest IV species"="Least", "Pick individual species"="Pick"), inline=FALSE)),
                                       shiny::uiOutput(outputId="IVSpeciesControl"),
                                       shiny::conditionalPanel(
                                         condition="input.IVPanel=='Graph'",
                                         shiny::hr(),
                                         shiny::actionButton(inputId="IVGraphButton", label="Display Options", class="btn btn-primary btn-block action-button options-toggle-btn", `data-target` = "ivOptions")),
                                       shiny::conditionalPanel(
                                         condition="input.IVPanel=='Table'",
                                         shiny::hr(),
                                         shiny::downloadButton(outputId="IVTableDownload", label="Save Table (.csv)", class="btn btn-primary btn-block")))),
                    htmltools::tags$div(
                      id = "toggle_iv",
                      class = "sidebar-toggle-tab",
                      title = "Close data control panel",
                      htmltools::tags$span("\u00ab"))),
                  shiny::column(9, id = "ivMain", class = "collapsible-main-panel", style = "position: relative;",
                                htmltools::tags$div(class = "info-icon-btn", `data-target` = "ivInfo", title = "About this page", "?"),
                                htmltools::tags$div(id = "ivInfoOverlay", class = "info-popup-overlay"),
                                htmltools::tags$div(id = "ivInfoBox", class = "info-popup-box",
                                                    htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                                                    htmltools::includeHTML("www/IVPlot.html"),
                                                    htmltools::includeHTML("www/AboutShared.html")),
                                shiny::tabsetPanel(id="IVPanel",type="pills",
                                                   shiny::tabPanel(value="Graph",
                                                                   htmltools::tags$div(title="Graph the data","Graph"),
                                                                   htmltools::tags$div(id = "ivPlotContainer", title="Graph of IV",
                                                                                       shiny::br(),
                                                                                       shiny::uiOutput("ivReport"),
                                                                                       shiny::conditionalPanel(
                                                                                         condition = "input.IVPark == null || input.IVPark == '' || (input.IVSpeciesType == 'Pick' && (input.IVSpecies == null || input.IVSpecies.length == 0))",
                                                                                         htmltools::tags$div(
                                                                                           style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                                                                                           htmltools::tags$p("There are no results for this combination of choices. Please select a park, species, or plant type."),
                                                                                           shiny::uiOutput("ivGraphImage"))),
                                                                                       shiny::conditionalPanel(
                                                                                         condition = "!(input.IVPark == null || input.IVPark == '' || (input.IVSpeciesType == 'Pick' && (input.IVSpecies == null || input.IVSpecies.length == 0)))",
                                                                                         plotly::plotlyOutput("IVPlot",height="auto")),
                                                                                       shiny::uiOutput("IVLimitWarning")),
                                                                   
                                                                   htmltools::tags$div(id = "ivOptionsOverlay", class = "info-popup-overlay"),
                                                                   htmltools::tags$div(id = "ivOptionsBox", class = "info-popup-box",
                                                                                       htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                                                                                       htmltools::tags$div(
                                                                                         style = "display: flex; flex-wrap: wrap; align-items: center; justify-content: flex-start; gap: 12px; margin-bottom: 10px;",
                                                                                         shiny::h4("Display Options", style = "margin: 0;"),
                                                                                         shiny::actionButton(inputId = "IVResetDisplay", label = "\u21ba Reset Display Options",
                                                                                                             class = "btn btn-default btn-sm")),
                                                                                       shiny::tags$div(
                                                                                         style = "display: flex; flex-direction: column; align-items: center; gap: 16px;",
                                                                                         # row 1: base color + font size
                                                                                         shiny::tags$div(
                                                                                           style = "display: flex; flex-wrap: wrap; gap: 15px; justify-content: center;",
                                                                                           shiny::tags$div(
                                                                                             shiny::selectizeInput("IVBaseColor","Bar Color (Total):",choices=COLORNAMES, selected="green4",width="125px")),
                                                                                           shiny::tags$div(
                                                                                             shiny::sliderInput("IVFontSize", "Font Size", min=6, max=18, value=12, step=2,width="175px"),
                                                                                             shiny::uiOutput("IVFontSizeNotice"))),
                                                                                         # row 2: component colors + shared notice
                                                                                         shiny::tags$div(
                                                                                           style = "display: flex; flex-direction: column; align-items: center; gap: 6px;",
                                                                                           shiny::tags$div(
                                                                                             style = "display: flex; flex-wrap: wrap; gap: 15px; justify-content: center;",
                                                                                             shiny::selectizeInput("IVDensityColor","Density Color:",choices=COLORNAMES,
                                                                                                                   selected = if ("green4" %in% COLORNAMES) "green4" else COLORNAMES[[1]],
                                                                                                                   width="125px"),
                                                                                             shiny::selectizeInput("IVSizeColor","Size Color:",choices=COLORNAMES,
                                                                                                                   selected = if ("chartreuse" %in% COLORNAMES) "chartreuse" else COLORNAMES[[1]],
                                                                                                                   width="125px"),
                                                                                             shiny::selectizeInput("IVDistributionColor","Distribution Color:",choices=COLORNAMES,
                                                                                                                   selected = if ("yellow" %in% COLORNAMES) "yellow" else COLORNAMES[[1]],
                                                                                                                   width="125px")),
                                                                                           shiny::tags$div(
                                                                                             style = "text-align: center;",
                                                                                             shiny::uiOutput("IVComponentColorNotice")))))),
                                                   shiny::tabPanel(htmltools::tags$div(title="See all data in a table","Data table"),
                                                                   value="Table",
                                                                   htmltools::tags$div(style = "padding: 5px", 
                                                                                       shiny::br(),
                                                                                       shiny::uiOutput("ivReportTable"),
                                                                                       shiny::h3(shiny::textOutput("IVTableTitle")),
                                                                                       shiny::hr(),
                                                                                       shiny::conditionalPanel(
                                                                                         condition = "input.IVPark == null || input.IVPark == '' || (input.IVSpeciesType == 'Pick' && (input.IVSpecies == null || input.IVSpecies.length == 0))",
                                                                                         htmltools::tags$div(
                                                                                           style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                                                                                           htmltools::tags$p("There are no results for this combination of choices. Please select a park, species, or plant type."),
                                                                                           shiny::uiOutput("ivTableImage"))),
                                                                                       shiny::conditionalPanel(
                                                                                         condition = "!(input.IVPark == null || input.IVPark == '' || (input.IVSpeciesType == 'Pick' && (input.IVSpecies == null || input.IVSpecies.length == 0)))",
                                                                                         DT::dataTableOutput("IVData"))
                                                                   )
                                                   ) # close data table
                                ) # close tabsetpanel
                  ) # close main panel
                ) # close fluidrow
), # close iv

############################## Species Lists
shiny::tabPanel(id="SpeciesPanel",
                htmltools::tags$div(title="Lists of plants found in the parks", "Species Lists"),
                shiny::fluidRow(
                  shiny::column(
                    width = 3,
                    id = "SpeciesControls",
                    class = "sidebar-col-outer",
                    htmltools::tags$div(
                      id = "spSlideWrap",
                      class = "sidebar-slide-wrap",
                      shiny::wellPanel(id = "specDataPanel", class="panel panel-default controls",
                                       shiny::h4("Species Data:", class="panel-heading"),
                                       htmltools::tags$div(class = "req-note", htmltools::tags$span("*", style = "color:red; font-weight:bold;"),"Required field"),
                                       htmltools::tags$div(
                                         title="Select the type of species list", 
                                         shiny::radioButtons(inputId="SpListType", label="Select a species list:",
                                                             choices=stats::setNames(
                                                               base::c("Monitoring", "NPSpecies"),
                                                               base::c(base::paste0(NETWORK, ": Vascular plants in the monitorng plots"), "NPSpecies: All vascular plants known from the park")))),
                                       htmltools::tags$div(title="Park determines the plots and species shown on map and table",shiny::uiOutput("SpListParkControl")),
                                                                              shiny::conditionalPanel(condition="input.SpListType=='Monitoring'",
                                                               htmltools::tags$div(title="Select a park area (optional):", shiny::uiOutput("SpListSubunitControl")),
                                                               htmltools::tags$div(
                                                                 title = "Click a plot to select/deselect it, or use the rectangle tool to select several at once",
                                                                 style = "margin-bottom: 10px;",
                                                                 htmltools::tags$label("Plots:"),
                                                                 htmltools::tags$div(id = "SpListPlotMapOverlay"),
                                                                 htmltools::tags$div(id = "SpListPlotMapWrapper",
                                                                  leaflet::leafletOutput("SpListPlotMap", height = "340px")),
                                                                 htmltools::tags$div(
                                                                   style = "display: flex; gap: 8px; margin-top: 6px;",
                                                                   shiny::actionButton(inputId = "SpListSelectAllPlots", label = "Select All Plots", class = "btn btn-default btn-sm", style = "flex:1;", title = "Select every plot on the map"),
                                                                   shiny::actionButton(inputId = "SpListResetPlots", label = "\u21ba Clear All Plots", class = "btn btn-default btn-sm", style = "flex:1;", title = "Clear all plot selections")),
                                                                 htmltools::tags$div(title = "Number of plots currently selected, out of the total available", style = "font-size: 11px; color: #888; margin-top: 4px;",
                                                                   shiny::textOutput("SpListPlotCountLabel", inline = TRUE)))),
                                       shiny::conditionalPanel(condition="input.SpListType=='Monitoring'",
                                                               shiny::hr(),
                                                               shiny::h5("Advanced Species List Filters (optional):"),
                                                               htmltools::tags$div(title="Filter by plant family", shiny::uiOutput("SpFamilyControl")),
                                                               htmltools::tags$div(title="Filter by genus", shiny::uiOutput("SpGenusControl")),
                                                               htmltools::tags$div(title=base::paste0("Native or non-native to the ", NETWORK, " region; nativity does not indicate species' invasive status"), shiny::radioButtons(inputId="SpNativity", label="Nativity status:", 
                                                                                                      choices=base::c("All"="All","Native"="Native","Non-native"="Non-native"), selected="All")),
                                                               htmltools::tags$div(title="Species may match more than one; 'All' includes species with no growth habit assigned)", 
                                                                                   shiny::uiOutput("SpGrowthHabitControl"))),
                                       shiny::conditionalPanel(
                                         condition = "output.hasSpPark",
                                         shiny::hr(),
                                         shiny::downloadButton(outputId="SpeciesTableDownload", label="Save Table (.csv)", class="btn btn-primary btn-block")))),
                    htmltools::tags$div(
                      id = "toggle_sp",
                      class = "sidebar-toggle-tab",
                      title = "Close data control panel",
                      htmltools::tags$span("\u00ab"))),
                  shiny::column(9, id = "spMain", class = "collapsible-main-panel", style = "position: relative;",
                                shiny::br(), shiny::br(),
                                htmltools::tags$div(class = "info-icon-btn", `data-target` = "spInfo", title = "About this page", "?"),
                                htmltools::tags$div(id = "spInfoOverlay", class = "info-popup-overlay"),
                                htmltools::tags$div(id = "spInfoBox", class = "info-popup-box",
                                                    htmltools::tags$button(class = "info-popup-close", "\u00d7"),
                                                    htmltools::includeHTML("www/AboutLists.html")),
                                shiny::h3(shiny::textOutput("SpeciesTableTitle")),
                                shiny::uiOutput("NPSpeciesLink"),
                                shiny::uiOutput("SpTableMobileNotice"),
                                shiny::hr(),
                                shiny::conditionalPanel(
                                  condition = "!output.hasSpPark",
                                  htmltools::tags$div(
                                    style = "text-align:center; display:flex; flex-direction:column; align-items:center; padding:20px; color:#555; font-size:15px;",
                                    htmltools::tags$p("Please select a park to view its vascular species data."),
                                    shiny::uiOutput("spTableImage"))),
                                shiny::conditionalPanel(
                                  condition = "output.hasSpPark",
                                  DT::dataTableOutput("SpeciesTable"))
                                        
                  ) # close main panel
                ) # close fluidrow
), # close sp list

##################### About
    tabPanel(
      tags$div(title="About the project", "About"),
      tags$base(target="_blank"),
      ABOUTTAB
    )# close about 

)#end shiny::navbarPage()
