"
I am signalled when a value of a configuration file cannot be converted to the type its property declares, e.g. `""chapterLevel"" : ""two""` for a property declared by a `NumberConfigurationItem`. My message names the property and the value, for the author of the file.

## Examples

```
ChrysalInvalidValue instanceForAWordGivenAsANumber
```

## Design Rationale

- I live in Chrysal-Runtime, next to `ChrysalConfiguration`, because I am signalled by the code generated into configuration classes, which do not depend on the Chrysal generator.
- I am a class of my own, not a plain `Error`, so that a tool reading a configuration can tell a mistake of the author of the file from a bug of the tool, and report only my message.

## Life cycle: who signals me and who handles me

1. `ChrysalConfiguration>>numberFrom:named:` signals me; the `convert…:` methods that `NumberConfigurationItem>>domainValueConversionString` generates call it while a configuration is read (`ChrysalConfiguration>>setConvertedValueOfDeclaredProperty:`).
2. A tool handles me: e.g. Pillar lists me in `ClapPillarCommand class>>authorErrorClasses` and prints my message as one line.
"
Class {
	#name : 'ChrysalInvalidValue',
	#superclass : 'Error',
	#category : 'Chrysal-Runtime',
	#package : 'Chrysal-Runtime'
}

{ #category : 'instances' }
ChrysalInvalidValue class >> instanceForAWordGivenAsANumber [

	<sampleInstance>
	^ self new
		  messageText: 'headingLevelOffset ''three'' must be a number, e.g. "headingLevelOffset" : 3';
		  yourself
]
