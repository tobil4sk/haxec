package unit.hxcpp_issues;

import utest.Assert;

class Issue581 extends Test {
	function test():Void {
		Assert.isNull(new ListOfOmapKey(new StdOmap<Int, String>()).first());
	}
}

@:generic @:remove
private class StdOmap<K, V> implements IOmap<K, V> {
	public function new() return;
	public function first():Null<V> {
		var v = null;
		return v;
	}
	public function resolveName(v:V):Null<K> return null;
}

private class ListOfOmapKey<K, V> implements IList<K> {
	private var omap:IOmap<K, V>;
	public function new(omap:IOmap<K, V>) this.omap = omap;
	public function first():Null<K> {
		var v = this.omap.first();
		return this.omap.resolveName(v);
	}
}

private interface IOmap<K, V>
extends IList<V>
extends IOmapRemove<K, V>
{
	function resolveName(v:V):Null<K>;
}

private interface IList<V>
{
	function first():Null<V>;
}

private interface IOmapRemove<K, V> extends IList<V> { }
