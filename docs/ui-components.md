# Ready-made components

`lynh ui:add Card` copies a component into `ui/components/`. From then on it is yours: change it as you like. `lynh ui:list` names them.

| | |
|---|---|
| `Button` | a link that looks like a button |
| `Card` | a box with a heading around its children |
| `Badge` | a small label for a status |
| `StatCard` | one figure with its label and trend |
| `FormField` | a field of a form with its label and its error |
| `DataTable` | rows with a search field that works in the browser |
| `Tabs`, `Modal`, `Toast` | tabs, a dialog, a message |

The first lines of each file show how it is used:

```html
<Card title="Orders">
    <StatCard label="Today" value="12" trend="+2" />
    <DataTable columns={["Name", "Cents"]} rows={[ [p.name, tshow p.cents] | p <- products ]} />
</Card>
```

They have class names (`card`, `btn btn-primary`, `badge badge-success`, `table`, ...) and no CSS of their own.
