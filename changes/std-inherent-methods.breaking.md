### Source changes

#### Standard library API

**The `…Methods` traits are gone.** `net.ConnectionMethods`,
`url.UrlMethods`, `xml.NodeMethods` and the like each had one implementor,
whose methods are now its own. Calls stay as they are. Take the type where a
bound or an import named the trait.
