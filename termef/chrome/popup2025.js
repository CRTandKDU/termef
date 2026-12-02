// Chrome variant of the experimental TerMef extension
// Author: J.-M. Chauvet
// Versions:
//     Termef API types update -- Wednesday, July 23, 2025
//     Revised Wednesday, December 2, 2026
//     curl https://terminologie.finances.gouv.fr/search/infobox?q=agent | jq ".items[] | .attributes[] | if .attribute==\"Nom\" then .values[0] else empty end "

var  termefselection = [];

// Instantiating <ul/> into a jstree and binding events (double-clicks on item line)
const initfill = () => {
    jQuery('#jstree_demo_div')
	.jstree()
	.bind("dblclick.jstree", function (evt) {
	    let tree = jQuery(this).jstree();
	    let node = tree.get_node(evt.target);
 	    // var nodePath = tree.get_path(node).join("/");
	    let href = node['li_attr']['href'];
	    // console.log(href);
	    // Do some action
	    if( undefined != href ){
		chrome.tabs.create({ url: href });
	    }
	});
};

// Finding related terms
const get_related = (uri) => {
    console.log( uri );
    return new Promise( (resolve) => {
	jQuery.ajax( "https://terminologie.finances.gouv.fr/topics?appLang=fr-FR&dataLang=FR&restrictToVocab=false&uri=" + uri,
		     {
			 success: (data, textStatus, jqXHR ) => {
			     resolve( data );
			 },
			 error: ( jqXHR, textStatus, errorThrown ) => {
			     console.log( errorThrown );
			     resolve( "" );
			 }
		     });
		     
    });
}

// Building the HTML subtree of related terms
const subtree_related = async (uri) => {
    let idn;
    let asso;
    let subsubtree = "";
    let query = uri.substring(0, uri.length - 1);
    let data = await jQuery.ajax(
	{ url: "https://terminologie.finances.gouv.fr/topics?appLang=fr-FR&dataLang=FR&restrictToVocab=false&uri=" + query
	});
    let assoc = data["properties"].find( prop => prop['propName'] == "Concept associé" );
    // console.log( assoc );
    if( assoc ){
	asso = assoc['propValues'].find( prop => prop['propName'] == "associé" );
	if( asso ){
	    subsubtree = "<li>Voir aussi: <ul>";
	    for( idn in asso['propValues'] ){
		subsubtree += `<li data-jstree='{"icon":"images/linkto.png"}' href="https://terminologie.finances.gouv.fr/index#Concept:tab=graph;uri=${asso['propValues'][idn]['uri']};">${asso['propValues'][idn]['display']}</li>`;
		// console.log( "cf.", asso['propValues'][idn]['display'] );
	    }
	    subsubtree += "</ul></li>";
	}
    }
    // console.log( subsubtree );
    return subsubtree;
}

// Ancillary to reverse date string
const dpjo_to_url = ( dpjo ) => {
    let d = dpjo.split('/');
    let url = d.reverse().join('/');
    return `https://www.legifrance.gouv.fr/jorf/jo/${url}`;
}

// Building the main tree HTML
const infobox_subtree = async ( term ) => {
    let subtree = `<li data-jstree='{"icon":"images/linkto.png"}' href="${term['url']} data-jstree='{"icon":"images/blank.png"}'><b>${term['name']}</b></li>`;
    let idn, idp;
    // Domains
    subtree += '<li>Domaines<ul>';
    for( idn in term['domn'] ){
	let domains = [];
	for( idp in term['domn'][idn] ){
	    domains.push( term['domn'][idn][idp]['name'] );
	}
	let s_domain = `<li data-jstree='{"icon":"images/linkto.png"}' href="${ term['domn'][idn][0]['value'] } data-jstree='{"icon":"images/blank.png"}'>${domains.join(' > ')}</li>`;
	subtree += s_domain;
    }
    subtree += '</ul></li>';
    // Definition
    if( undefined != term['abbr'] ){
	subtree += `<li data-jstree='{"icon":"images/blank.png"}'>Abréviations: ${term['abbr']['values'].join()}</li>`;
    }
    if( undefined != term['fabb'] ){
	subtree += `<li data-jstree='{"icon":"images/blank.png"}'>Formes abrégées: ${term['fabb']['values'].join('; ')}</li>`;
    }
    if( undefined != term['defn'] ){
	subtree += `<li data-jstree='{"icon":"images/blank.png"}'>Définition: ${term['defn']}</li>`;
    }
    // Notes
    if( undefined != term['note'] ){
	subtree += '<li>Note<ul>';
	for( idn in term['note']['values'] ){
	    subtree += `<li data-jstree='{"icon":"images/blank.png"}'>${term['note']['values'][idn]}</li>`;
	}
	subtree += '</ul></li>';
    }
    // Additional data
    if( undefined!= term['eetr'] ){
	subtree += `<li data-jstree='{"icon":"images/blank.png"}'>Équivalent étranger: ${term['eetr']['values'].join()}</li>`;
    }
    if( undefined!= term['dpjo'] ){
	subtree += `<li data-jstree='{"icon":"images/linkto.png"}'  href="${dpjo_to_url(term['dpjo']['values'][0])}">Date de parution au JO: ${term['dpjo']['values'].join()}</li>`;
    }
    if( undefined!= term['srce'] ){
	subtree += `<li data-jstree='{"icon":"images/blank.png"}'>Source: ${term['srce']['values'].join()}</li>`;
    }
    //
    let uri = term['url'].split( "uri=" )[1];
    if( undefined != uri ){
	subtree += await subtree_related( uri );
    }
    return subtree;
}

// Formatting TerMef results as an HTML nested list for `jsTree'
const infobox = async ( data ) => {
    let idn;
    let resp = "<ul>";
    let data_by_domains = [];
    // Iterate over returned terms (and associated properties)
    for( idn in data['items'] ){
	let t_att_name = data['items'][idn]["attributes"].find( att => att['attribute'] == "Nom" );
	let t_att_domn = data['items'][idn]["attributes"].find( att => att['attribute'] == "Domaine" );
	let t_att_defn = data['items'][idn]["attributes"].find( att => att['attribute'] == "Définition" );
	let t_att_urls = data['items'][idn]["attributes"].find( att => att['attribute'] == "URL source" );
	let t_att_note = data['items'][idn]["attributes"].find( att => att['attribute'] == "Note" );
	let t_url = data['items'][idn]["url"];
	let t_att_abbr = data['items'][idn]["attributes"].find( att => att['attribute'] == "Abréviation" );
	let t_att_fabb = data['items'][idn]["attributes"].find( att => att['attribute'] == "Forme abrégée" );
	let t_att_empl = data['items'][idn]["attributes"].find( att => att['attribute'] == "Employé pour" );
	let t_att_eetr = data['items'][idn]["attributes"].find( att => att['attribute'] == "Équivalent étranger" );
	let t_att_dpjo = data['items'][idn]["attributes"].find( att => att['attribute'] == "Date de parution au JO" );
	let t_att_srce = data['items'][idn]["attributes"].find( att => att['attribute'] == "Source" );

	// Filter
	if( undefined != t_att_name &&
	    undefined != t_att_domn && t_att_domn["values"].length > 0 &&
	    undefined != t_att_defn
	  ){
	    // Filter by top domain according to `termefselection`
	    if( 0 == termefselection.length ||
		termefselection.includes( t_att_domn["values"][0][0]['name'] ) ){
		data_by_domains.push( {
		    'name': t_att_name["values"][0],
		    'domn': t_att_domn["values"],
		    'defn': t_att_defn["values"][0],
		    'urls': t_att_urls,
		    'url' : t_url,
		    'abbr': t_att_abbr,
		    'fabb': t_att_fabb,
		    'empl': t_att_empl,
		    'note': t_att_note,
		    'eetr': t_att_eetr,
		    'dpjo': t_att_dpjo,
		    'srce': t_att_srce
		} );
	    }
	}
    }
    console.log( data_by_domains );
    // Sort and additional filter if necessary
    data_by_domains.sort(
	function( obja, objb ){
	    let x = obja['domn'][0][0]['name'].toLowerCase();
	    let y = objb['domn'][0][0]['name'].toLowerCase();
	    if (x < y) {return -1;}
	    if (x > y) {return 1;}
	    return 0;
	});
    // Build HTML response
    for( idn in data_by_domains ){
	if( undefined!= data_by_domains[idn]['name'] ){
	    resp += `<li href="${data_by_domains[idn]['url']}"><a href="${data_by_domains[idn]['url']}">${data_by_domains[idn]['domn'][0][0]['name']}: ${data_by_domains[idn]['name']}</a>`;
	    // Subtree for a term
	    resp += `<ul>${await infobox_subtree( data_by_domains[idn] )}</ul></li>`;
	}
    }
    resp += '</ul>';
    // console.log( resp );
    jQuery('#jstree_demo_div').jstree('destroy');
    jQuery('#jstree_demo_div').empty();
    jQuery('#jstree_demo_div').append(resp);
    jQuery( initfill() );

    return resp;
};

//----------------------------------------------------------------------------------------------
// Forget about saving last tree as it is likely too long for chrome.storage!

// function getData(sKey) {
//   return new Promise(function(resolve, reject) {
//     chrome.storage.local.get(sKey, function(items) {
//       if (chrome.runtime.lastError) {
//         console.error(chrome.runtime.lastError.message);
//         reject(chrome.runtime.lastError.message);
//       } else {
//         resolve(items[sKey]);
//       }
//     });
//   });
// }


// getData('color').then(function(item) {
//     console.log(item);
// });

// Set up default HTML (see `background.js') or result of last query
// chrome.storage.sync.get("color", 
//     (data) => {
// 	console.log( data );
// 	jQuery('#jstree_demo_div').empty();
// 	jQuery('#jstree_demo_div').append(data.color);
// 	jQuery( initfill() );
// 	// jQuery('#infobox').val( color );
//     });


// Retrieving selected list of domains, set up in the Options page, from Chrome storage
chrome.storage.sync.get( 'termefselection', (data) => {
    // Set global
    termefselection = data.termefselection;
    console.log( data.termefselection );
    if( undefined == termefselection ||	0 == termefselection.length ){
	jQuery( "#options" ).text( "R\xE9f\xE9rentiels : tous" );
    }
    else{
	jQuery( "#options" ).text( "R\xE9f\xE9rentiels : " + termefselection.join() );	
    }
});

//---------------------------------------------------------------------------------------
// Attaching `enter' key to query execution in the input field
jQuery( '#qtext' ).on( 'keypress', function(e) {
    if(e.which == 13) {
        $('#query').trigger('click');
    }
});

// When the button is clicked, get the term infobox
jQuery('#query').click( async () => {
    let [tab] = await chrome.tabs.query({ active: true, currentWindow: true });
    let color = jQuery('#qtext').val();
    // let query = '?q=' + color + '&s=1&mode=exact&field=label';
    let query = '?q=' + color + '&s=1&mode=begin&field=label';
    jQuery.ajax( "https://terminologie.finances.gouv.fr/search/infobox" + query,
		 {
		     success: (data, textStatus, jqXHR ) => {
			 console.log( "Query TERMEF -> ", data );
			 let resp = infobox( data );
			 // chrome.storage.sync.set({ 'color': resp }).then(
			 //     () => {
			 // 	 console.log( "Set color" );
			 // 	 chrome.storage.sync.get(["color"]).then((result) => {
			 // 	     console.log( result );
			 // 	 });
			 //     }
			 // );
		     },
		     error: ( jqXHR, textStatus, errorThrown ) => {
			 console.log( errorThrown );
			 jQuery('#infobox').val( "TerMef inaccessible!" );
		     }
		 });
});
