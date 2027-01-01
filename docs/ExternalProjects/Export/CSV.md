# CSV support in Pharo
Currently, Pharo provides one main framework to handle the [CSV format](https://en.wikipedia.org/wiki/Comma-separated_values): NeoCSV.

## NeoCSV
NeoCSV is maintained by Sven Van Caekenberghe on [github](https://github.com/svenvc/NeoCSV).
This section shows some quick examples but there is a great [documentation made by Sven](https://github.com/svenvc/docs/blob/master/neo/neo-csv-paper.md) and a chapter in [Enterprise Pharo (chapter 7)](https://books.pharo.org/enterprise-pharo/).

> NeoCSV provides utilities to map Smalltalk objects to CSV lines, this page does not cover this topic to avoid duplication with the great documentation available in [Sven's documentation](https://github.com/svenvc/docs/blob/master/neo/neo-csv-paper.md) and [Enterprise Pharo (chapter 7)](https://books.pharo.org/enterprise-pharo/). Check it out if you need to use such feature!

### Install
To install NeoCSV, simply execute the following code snippet in a playground:
```Smalltalk
Metacello new
	repository: 'github://svenvc/NeoCSV/repository';
	baseline: 'NeoCSV';
	load
```

### Parse CSV
- From `String`:
```Smalltalk
csvString := 'id,name
0,Julien
1,Cyril
2,Guillaume
'.
csvString readStreamDo: [ :readStream |
	(NeoCSVReader on: readStream)
		skipHeader;
		addIntegerField;
		addField;
		upToEnd ] "#(#(0 'Julien') #(1 'Cyril') #(2 'Guillaume'))"
```

- From `Stream`:
```Smalltalk
stream := 'id,name
0,Julien
1,Cyril
2,Guillaume
' readStream.

(NeoCSVReader on: stream)
	skipHeader;
	addIntegerField;
	addField;
	upToEnd
```

- Read from CSV file:
```Smalltalk
'/path/to/file.csv' asFileReference
	readStreamDo: [ :readStream |
		(NeoCSVReader on: readStream)
			skipHeader;
			addIntegerField;
			addField;
			upToEnd ]
```

### Generate CSV
Let `data` be defined as:
```Smalltalk
data := #(
(0 'Julien')
(1 'Cyril')
(2 'Guillaume')).
```

- To generate a CSV `String`:
```Smalltalk
String streamContents: [ :writeStream |
	(NeoCSVWriter on: writeStream)
		writeHeader: #(id name);
		nextPutAll: data ]
```

- To generate CSV on a `Stream`:
```Smalltalk
(NeoCSVWriter on: writeStream)
	writeHeader: #(id name);
	nextPutAll: data
```

- To write a CSV file:
```Smalltalk
'/path/to/file.csv' asFileReference
	writeStreamDo: [ :writeStream |
		(NeoCSVWriter on: writeStream)
			writeHeader: #(id name);
			nextPutAll: data ]
```
