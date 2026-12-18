

getServer = function(x) {
	shiny::shinyServer(server.app)
}

### DT Tables:
# dom = "tipl"
# t = Table;  = Info; p = Pagination; l = Length ???;

server.app = function(input, output, session) {
	# Global Options
	options = list(
		url = NULL,  # use/override url hardcoded in function read.html();
		urlArchive = "https://cran.r-project.org/src/contrib/Archive/",
		title.stripWords = c("^A +", "^An +"),
		fltRegCaseInsens_Words = TRUE,
		csv.sep = ",",
		NULLARG = NULL
	);
	
	# Dynamic variable
	values = reactiveValues(
		ActiveTab  = "Not", # Active Tab
		stripQuotes = TRUE,
		# Data:
		fullData   = NULL,  # Initial Data
		dfFltData  = NULL,  # Filtered Data
		dfSearch   = NULL,  # Data filtered by Advanced Search
		dfSearchSelected = NULL, # Packages selected in Search-table;
		dfWords    = NULL,  # Words in Titles
		dfPkgWords = NULL,  # Packages containing specific Word;
		dfReverse  = NULL,  # Reverse Dependencies
		dfArchived = NULL,  # Archived Packages
		fltMain    = NULL,  # Active Filter
		fltHist    = as.filter.df(filter.regex),   # Filter History
		fltRegex   = TRUE,
		fltCaseInsens = TRUE,  # Filter: Case Insensitive
		fltCaseInsensAdv = TRUE,
		fltWholeWord  = TRUE,  # View only exact word;
		chkFltNewer   = FALSE, # Filter: Show only newer Packages
		pkgsInstalled = NULL,  # Installed Packages
		pkgsInstalledCmp = NULL, # Newer Packages
		WordSource = "Data",   # Initial Source for Word-Tab;
		pageWord   = 0,
		statsType  = "Monthly",  # c("Yearly", "Monthly", "MonthlyAll")
		NULLARG = NULL
	);
	
	asDT = function(x, filter = "top", dom = NULL, regex = NULL) {
		# Options:
		varia = NULL;
		if(! is.null(dom)) varia = list(dom = dom);
		if(is.null(regex)) regex = values$fltRegex;
		opt = option.regex(regex, varia = varia);
		if(is.null(filter)) {
			DT::datatable(x, options = opt);
		} else {
			DT::datatable(x, filter = filter, options = opt);
		}
	}
	setPage = function(pg, tbl) {
		proxy = dataTableProxy(tbl);
		selectPage(proxy, pg);
	}
	getSelected = function(nameTable) {
		if( ! is.character(nameTable)) warning("Wrong table name!");
		id = input[[paste0(nameTable, "_rows_selected")]];
	}
	# Main Message:
	# Note: as table (inside table);
	data.MessageStart = function() {
		data.frame(Package = "Press the *All* button below to download the table of packages from CRAN.");
	}
	tblMessageDownload = function() {
		DT::datatable(data.MessageStart(),
			options = option.regex(TRUE, varia = list(dom = "t")));
	}
	
	# Reset Filters on Data table
	hasData = function() { ! is.null(values$fullData); }
	reset.tab = function() {
		if(values$ActiveTab != "Data" && hasData()) {
			values$ActiveTab  = "Data";
		}
	}
	
	observeEvent(input$menu.top, {
		thisTab = input$menu.top;
		prevTab = values$ActiveTab;
		if(prevTab == "Data") {
			if(thisTab == "Data") return();
			print("Switched away from Data!");
			# Filter only once:
			filter.byTable();
			values$ActiveTab = "Other";
			# if(! is.null(values$fltMain))
			#	values$fltMain = input$tblData_search_columns;
		} else if(thisTab == "Data") {
			values$ActiveTab = "Data";
		}
	})
	filter.byTable = function() {
		values$dfFltData = filter.byTable0();
	}
	filter.byTable0 = function() {
		id = input$tblData_rows_all;
		if(is.null(id)) {
			values$fullData;
		} else {
			values$fullData[id, ];
		}
	}
	filter.byTableSearch = function() {
		id = input$tblSearch_rows_all;
		if(is.null(id)) {
			values$dfSearch;
		} else {
			values$dfSearch[id, ];
		}
	}
	#
	option.regex = function(x, varia = NULL, caseInsens = TRUE) {
		opt = list(search = list(regex = x, caseInsensitive = caseInsens),
			searchHighlight = TRUE);
		if( ! is.null(varia)) opt = c(opt, varia);
		return(opt);
	}
	
	### Packages:
	
	### Web Download
	observeEvent(input$downloadPkgs, {
		values$fullData = read.html(
			url   = options$url,
			strip = options$title.stripWords,
			stripQuotes = values$stripQuotes
			);
		values$fltMain   = NULL;
		values$dfFltData = values$fullData;
		reset.tab();
	})
	### Load from CSV
	observeEvent(input$loadCSV, {
		file1 = input$loadCSV;
		if (is.null(file1)) 
			return(NULL);
		#
		x = read.csv(file1$datapath, sep = options$csv.sep);
		x$Date = as.Date(x$Date);
		values$fullData  = x;
		values$fltMain   = NULL;
		values$dfFltData = values$fullData;
		reset.tab();
	})
	### Open Package Page
	observeEvent(input$openPkgs, {
		id = input$tblData_rows_selected;
		openPackage(id, values$fullData);
	})
	observeEvent(input$openPkgsAdv, {
		id = input$tblSearch_rows_selected;
		openPackage(id, values$dfSearch);
	})
	
	### Filter: Today
	observeEvent(input$fltToday, {
		values$fltMain = input$tblData_search_columns;
		dt = as.Date(Sys.time());
		dt = c(dt, dt);
		output$tblData = DT::renderDT(dataTable(date = dt));
	})
	### Filter: 1 Week
	observeEvent(input$fltWeek, {
		values$fltMain = input$tblData_search_columns;
		dt = as.Date(Sys.time());
		dt = c(dt - 7, dt);
		output$tblData = DT::renderDT(dataTable(date = dt));
	})
	### Filter: 1 Month
	observeEvent(input$fltMonth, {
		values$fltMain = input$tblData_search_columns;
		dt = as.Date(Sys.time());
		# TODO: proper month;
		dt = c(dt - 28, dt);
		output$tblData = DT::renderDT(dataTable(date = dt));
	})
	
	### GoTo
	observeEvent(input$btnGOTO, {
		tbl = values$dfFltData;
		if(is.null(tbl)) return();
		val = input$inGOTO;
		if(is.null(val) || nchar(val) == 0) return();
		#
		isNum = grepl("^[0-9]+$", val);
		if(isNum) {
			pg = as.integer(val);
		} else {
			# First Letter:
			if(nchar(val) == 1) val = paste0("^", val);
			if(options$fltRegCaseInsens_Words) {
				val = paste0("(?i)", val);
			}
			id  = input$tblData_rows_all;
			sTt = tbl$Title[id];
			val = grepl(val, sTt);
			pg  = which(val);
			if(length(pg) == 0) return();
			pg = pg[1];
			pg = (pg - 1) %/% 10 + 1;
		}
		setPage(pg, 'tblData');
	})
	
	
	### Options: Data
	observeEvent(input$chkRegex, {
		isRegex = input$chkRegex;
		values$fltRegex = isRegex;
		values$fltMain = input$tblData_search_columns;
		output$tblData = DT::renderDT(dataTable());
	})
	observeEvent(input$chkCase, {
		isCaseIns = input$chkCase;
		values$fltCaseInsens = isCaseIns;
		values$fltMain = input$tblData_search_columns;
		output$tblData = DT::renderDT(dataTable());
	})
	### Filters
	observeEvent(input$tblData_search_columns[[2]], {
		flt = input$tblData_search_columns[[2]];
		# print(input$tblData_search_columns[[2]]);
		if(flt == "") return();
		fltLast = values$fltHist$Flt;
		len = length(fltLast);
		if(len == 0) {
			values$fltHist = as.filter(flt, isRegex = values$fltRegex);
			return();
		}
		fltLast = fltLast[len];
		fltNew  = as.filter(flt, isRegex = values$fltRegex);
		# if(flt == fltLast) return();
		# TODO: strip only if ! ML;
		if( ! is.na(pmatch(strip.filter(fltLast), flt))) {
			# does NOT catch all variants of newly typed input!
			values$fltHist[len, ] = fltNew;
		} else {
			values$fltHist = rbind(values$fltHist, fltNew);
		}
		# Reset Selection:
		selectRows(dataTableProxy('tblData'), NULL);
	})
	
	### Reverse Dependencies
	observeEvent(input$btnReverse, {
		id = getSelected("tblData");
		if(is.null(id)) {
			values$dfReverse = NULL;
			return();
		}
		# Last Selected
		len = length(id);
		id  = id[len];
		pkg = values$fullData$Package[id];
		#
		x = read.reverseDependencies(pkg);
		values$dfReverse  = x;
		output$tblReverse = DT::renderDT(
			DT::datatable(x, filter = 'top',
				options = option.regex(values$fltRegex)));
	})
	
	### Advanced Search
	# Note: currently reuses values$fltRegex;
	observeEvent(input$btnSearch, {
		txtRegex = input$inputSearch;
		x = filter.tbl(txtRegex, values$dfFltData, values$fltCaseInsensAdv);
		fltNew = as.filter(txtRegex, isRegex = values$fltRegex, isML = TRUE);
		values$fltHist   = rbind(values$fltHist, fltNew);
		values$dfSearch  = x;
		output$tblSearch = DT::renderDT(
			DT::datatable(x, filter = 'top',
				options = option.regex(values$fltRegex, varia = list(dom = "tipl"))));
	})
	# View Selected Packages
	observeEvent(input$btnSearchViewSel, {
		x = values$dfSearch;
		if(is.null(x)) {
			output$txtSearchMsg = renderText("");
			return();
		}
		id = input$tblSearch_rows_selected;
		if(is.null(id)) {
			output$txtSearchMsg = renderText("No packages selected!");
			return();
		}
		output$txtSearchMsg = renderText("");
		values$dfSearchSelected = x[id,];
	})
	output$tblSearchSelected = DT::renderDT({
		x = values$dfSearchSelected;
		if(is.null(x)) return();
		DT::datatable(x, filter = 'top',
				options = option.regex(values$fltRegex, varia = list(dom = "tipl")));
	})
	
	### Tables
	
	### Main Data
	dataTable = function(date = NULL) ({
		if(is.null(values$fullData)) {
			return(tblMessageDownload());
		}
		flt = as.filter.tbl(values$fltMain, date=date);
		DT::datatable(values$fullData, filter = 'top',
			options = option.regex(values$fltRegex, varia = flt,
				caseInsens = values$fltCaseInsens));
	})
	
	### Installed Packages
	output$tblPkgsInstalled = DT::renderDT({
		tblPkgs = values$fullData;
		if(is.null(tblPkgs)) {
			return();
		}
		pkgs = values$pkgsInstalled;
		if(is.null(pkgs)) {
			pkgs = ls.pkg();
			cat("Finished reading Installed packages.\n");
			values$pkgsInstalled = pkgs;
		}
		if(nrow(pkgs) == 0) return();
		# Merge w. CRAN:
		pkgs = merge(pkgs, values$fullData, by = "Package", all.x = TRUE);
		ids  = match(c("Date (I)", "Repository"), names(pkgs));
		pkgs = cbind(pkgs[- ids], pkgs[ids]);
		# Newer Packages
		if(values$chkFltNewer) {
			isNewer = pkgs$Date > pkgs[, "Date (I)", drop = TRUE];
			isNA = is.na(isNewer);
			if(any(isNA)) {
				isNewer[isNA] = FALSE;
				cat("Archived or NOT CRAN packages: ", sum(isNA), "\n");
			}
			pkgs = pkgs[isNewer,];
			if(nrow(pkgs) == 0) cat("NO newer packages!\n");
		}
		values$pkgsInstalledCmp = pkgs;
		# Table:
		DT::datatable(pkgs, filter = 'top',
			options = option.regex(values$fltRegex,
				varia = list(dom = "tip\nl"),
				caseInsens = values$fltCaseInsens));
	})
	observeEvent(input$btnUpdatePkgs, {
		values$pkgsInstalled = ls.pkg();
		cat("Finished reading Installed packages.\n");
	})
	observeEvent(input$btnPrintInstalledPkg, {
		pkgs = values$pkgsInstalledCmp;
		if(is.null(pkgs) || nrow(pkgs) == 0) return();
		id = input$tblPkgsInstalled_rows_all;
		x = pkgs$Package[id];
		x = paste("\"", x, "\"", sep = "");
		len = (length(x) %/% 10) + 1;
		idS = seq(0, len - 1);
		idS = idS*10 + 1;
		idE = idS + 9; idE[len] = length(x);
		txt = sapply(seq_along(idS), \(id){
			paste(x[seq(idS[id], idE[id])], collapse = ", ");
		});
		cat(txt, sep = "\n");
	})
	# Filter: Only Newer Packages
	observeEvent(input$chkFltNewer, {
		values$chkFltNewer = input$chkFltNewer;
	})
	# Open Selected Package
	observeEvent(input$btnOpenInstalledPkg, {
		pkg = values$pkgsInstalledCmp;
		if(is.null(pkg)) {
			openPackage(NULL, NULL);
			return();
		}
		id = input$tblPkgsInstalled_rows_selected;
		sPkg = pkg$Package[id][1];
		idData = match(sPkg, values$fullData$Package);
		openPackage(idData, values$fullData);
	})
	
	### Words
	output$tblWords = DT::renderDT({
		x = getWordSource();
		if(is.null(x)) return();
		x = x$Title;
		cat("Data-Rows: ", length(x), "\n");
		sW = as.words(x);
		values$dfWords = sW;
		asDT(sW, dom = "tpil");
	})
	getWordSource = reactive({
		if(values$WordSource == "Data") {
			x = values$dfFltData;
		} else {
			x = values$dfSearch;
		}
		return(x);
	})
	
	getWordPage = function() {
		val = input$inPageTblWords;
		if(is.null(val) || nchar(val) == 0) return(0);
		isNum = grepl("^[0-9]", val);
		if(isNum) {
			pg = as.integer(val);
			if(is.na(pg)) return(0);
		} else {
			if(options$fltRegCaseInsens_Words) {
				val = paste0("(?i)", val);
			}
			val = grepl(val, values$dfWords$Word);
			pg  = which(val);
			if(length(pg) == 0) return(0);
			pg = pg[1];
			pg = (pg - 1) %/% 10 + 1;
		}
		values$pageWord = pg;
	}
	observeEvent(input$btnGotoWord, {
		pg = getWordPage();
		values$pageWord = pg;
		if(is.null(pg) || pg == 0) return();
		setPage(pg, 'tblWords');
	})
	observeEvent(input$selWordSource, {
		values$WordSource = input$selWordSource;
	})
	
	observeEvent(input$chkWord, {
		values$fltWholeWord = input$chkWord;
	})
	observeEvent(input$btnViewByWord, {
		x  = getWordSource();
		if(is.null(x)) return();
		id = input$tblWords_rows_selected;
		if(length(id) == 0) return();
		sWords = values$dfWords$Word[id];
		idPkg  = getPkgsByWord(sWords, x, values$fltWholeWord);
		x = x[idPkg, ];
		values$dfPkgWords = x;
	})
	output$tblPkgsWords = DT::renderDT({
		x = values$dfPkgWords;
		if(is.null(x)) return();
		asDT(x, dom = "tip")
	});
	
	# Open Selected Package
	observeEvent(input$btnOpenPkgWord, {
		x  = values$dfPkgWords;
		if(is.null(x)) return();
		id = input$tblPkgsWords_rows_selected;
		openPackage(id, x);
	})
	
	getPkgsByWord = function(w, x, fltWholeWord, perl = FALSE) {
		# TODO: better quoting;
		w = paste0("\\Q", w, "\\E");
		w = paste0(w, collapse = "|");
		w = paste0("(?i)", w);
		if(fltWholeWord) {
			w = paste0(w, "(?![a-zA-Z])");
			# TODO: Left-boundary;
			perl = TRUE;
		}
		id = grepl(w, x$Title, perl = perl);
		id = which(id);
		return(id);
	}
	
	### Filter History
	output$tblFltHistory = DT::renderDT({
		DT::datatable(values$fltHist, filter = 'top',
			options = option.regex(values$fltRegex,
			varia   = list(dom = "tipl")));
	})
	# Copy Filter to Advanced Search-Tab
	observeEvent(input$btnFltApply, {
		id = input$tblFltHistory_rows_selected;
		if(length(id) == 0) {
			cat("Filter History: Nothing selected!\n");
			return();
		} else if(length(id) > 1) {
			id = id[length(id)]; # Last Selected Item
		}
		sFlt = values$fltHist$Flt[id];
		# Update Search-Box:
		updateTextInput(session, "inputSearch", value = sFlt);
	})
	
	### Stats
	output$tblStats = DT::renderDT({
		x = values$dfFltData;
		if(is.null(x)) return();
		if(values$statsType == "Yearly") {
			dtPckgs = cut(x$Date, "years");
		} else if(values$statsType == "MonthlyAll") {
			dtPckgs = cut(x$Date, "months");
		} else if(values$statsType == "Monthly") {
			dtPckgs = x$Date;
			lastYr  = as.Date(Sys.time()) - 365;
			dtPckgs = dtPckgs[dtPckgs >= lastYr];
			dtPckgs = cut(dtPckgs, "months");
		} else {
			warning("Invalid Stats!");
			return();
		}
		statsPckgs = data.frame(table(dtPckgs));
		names(statsPckgs)[1] = "Date";
		statsPckgs$Date = as.Date(statsPckgs$Date);
		# Plot:
		output$imgStatsPeriod = renderPlot({
			par.old = par(mar = c(4.2, 4.5, 0.5, 0.5) + 0.1);
			plot(statsPckgs, type = "l", lwd = 2, col = "#F03264");
			});
		# Table:
		DT::datatable(statsPckgs, filter = 'top',
			options = option.regex(values$fltRegex,
				varia = list(order = list(1, "desc"))));
	})
	
	# Statistics: Period / Bins
	observeEvent(input$selStatsPeriod, {
		values$statsType = input$selStatsPeriod;
	})
	
	### Archived Packages
	readArchive = function() {
		if(is.null(values$fullData)) return();
		print("Reading Archive");
		x = read.html2(options$urlArchive, idCols = c(2,3));
		names(x)[1] = "Package";
		x$Package = substr(x$Package, 1, nchar(x$Package) - 1);
		# nms = setdiff(x$Package, values$fullData$Package);
		# ids = match(nms, x$Package);
		ids = match(x$Package, values$fullData$Package, 0L) == 0L;
		x   = x[ids, ];
		values$dfArchived = x;
	}
	
	# Archived Packages
	output$tblArchived = DT::renderDT({
		readArchive();
		x = values$dfArchived;
		if(is.null(x)) return();
		DT::datatable(x, filter = 'top',
			options = option.regex(values$fltRegex,
				varia = list(order = list(2, "desc"))));
	})
	observeEvent(input$openPkgsArch, {
		id = input$tblArchived_rows_selected;
		openPackage(id, values$dfArchived);
	})
	
	### Save Packages
	output$savePkgs = downloadHandler(
		filename = function() {
			paste("Packages.", as.Date(Sys.time()), ".csv", sep = "");
		},
		content = function(file) {
			x = filter.byTable0();
			if(is.null(x)) return(NULL);
			write.csv(x, file, row.names = FALSE);
		}
	)
	output$savePkgWord = downloadHandler(
		filename = function() {
			paste("Packages.byWord.", as.Date(Sys.time()), ".csv", sep = "");
		},
		content = function(file) {
			x = values$dfPkgWords;
			if(is.null(x)) return(NULL);
			write.csv(x, file, row.names = FALSE);
		}
	)
	output$savePkgsAdv = downloadHandler(
		filename = function() {
			paste("Packages.", as.Date(Sys.time()), ".csv", sep = "");
		},
		content = function(file) {
			x = filter.byTableSearch();
			if(is.null(x)) return(NULL);
			write.csv(x, file, row.names = FALSE);
		}
	)
	
	### Help
	output$txtHelp <- renderUI({
		help.Pkg();
	})
}
