#ifndef TREE_CORE_H
#define TREE_CORE_H

#ifdef DEBUG_MODE
#include<iomanip>
#include<iostream>
#include<queue>
#endif // DEBUG_MODE

#include"dynamic_array.h"
#include"compare.hpp"
#include"memory.hpp"

template<class It, class NodeHndl>
struct _InsertReturnType {
	It			position;	// Inserted node iterator if inserted, otherwise the duplicate node iterator
	bool		inserted;	// Whether insertion took place
	NodeHndl	node;		// Node handle: Empty if inserted, otherwise contains the node that was not inserted
};

template<class DerivedT, class T>
struct _NodeHandleBase {
	using value_type = T;

	value_type& value() const noexcept {
		const auto& self = static_cast<const DerivedT&>(*this);
		return self.get_pointer()->value;
	}
};

/*
Node handle class serves as storage for nodes extracted from node-based containers.
CRTP is used to support static polymorphism instead of virtual functions because:
	- CRTP resolves polymorphism at compile time.
	- Virtual functions violates zero-overhead principle, adding extra footprint to every instance.
	- Virtual functions requires virtual destructor, introducing more runtime dispatch overhead.
*/
template<template<class...> class Base, class NodeT, class... Types>
class _NodeHandle : public Base<_NodeHandle<Base, NodeT, Types...>, Types...> {
private:
	using _NodePointer = typename NodeT::node_pointer;

	_NodeHandle(_NodePointer ptr) noexcept
		: _ptr(ptr) {}

public:
	template<class, template<class...> class>
	friend class _BSTree;

	_NodeHandle() noexcept
		: _ptr() {}

	_NodeHandle(const _NodeHandle&)				= delete;
	_NodeHandle& operator=(const _NodeHandle&)	= delete;

	_NodeHandle(_NodeHandle&& other) noexcept
		: _ptr(other._release()) {}

	_NodeHandle& operator=(_NodeHandle&& other) noexcept {
		// Always clear node handle, even when self-moving
		this->_clear();
		if (other._ptr && this != std::addressof(other)) { // Take ownership
			_ptr = other._release();
		}
		return *this;
	}

	~_NodeHandle() noexcept {
		this->_clear();
	}

	explicit operator bool() const noexcept {
		return _ptr != nullptr;
	}

	_NodePointer get_pointer() const noexcept {
		return _ptr;
	}

	[[nodiscard]] bool is_empty() const noexcept {
		return _ptr == nullptr;
	}

	void swap(_NodeHandle& other) noexcept {
		using std::swap;
		swap(_ptr, other._ptr);
	}

	friend void swap(_NodeHandle& lhs, _NodeHandle& rhs) noexcept {
		lhs.swap(rhs);
	}

private:
	static _NodeHandle _make(_NodePointer ptr) {
		return _NodeHandle(ptr);
	}

	void _clear() noexcept {
		if (_ptr) {
			NodeT::free_node(this->_release());
		}
	}

	_NodePointer _release() noexcept {
		return std::exchange(_ptr, nullptr);
	}

private:
	_NodePointer _ptr;
};

template<class KeyT, class... Args>
struct _InPlaceKeyExtractorBase {
	// By default we can't extract the key in the emplace family and must construct a node we might not use
	static constexpr bool isExtractable = false;
};

template<class KeyT>
struct _InPlaceKeyExtractorBase<KeyT, KeyT> {
	static constexpr bool isExtractable = true;

	static const KeyT& extract(const KeyT& key) noexcept {
		return key;
	}
};

template<class... Args>
using _InPlaceKeyExtractor = _InPlaceKeyExtractorBase<std::remove_cvref_t<Args>...>;

template<class KeyT, class T, class Comp, template<class> class NodeT, bool _isMulti>
class _BSTreeTraits {
public:
	using key_type		= KeyT;
	using value_type = T;
	using key_compare	= Comp;
	using value_compare = key_compare;

	using node_type		= NodeT<value_type>;
	using node_pointer	= typename node_type::node_pointer;

	using node_handle	= _NodeHandle<_NodeHandleBase, node_type, key_type>;

	static constexpr bool isMulti	= _isMulti;
	static constexpr bool isMap		= false;

	template<class... Args>
	using in_place_key_extractor = _InPlaceKeyExtractor<key_type, Args...>;

	static const key_type& key_from_node(const value_type& val) {
		return val;
	}
};

/*
Tree traversal order API:
InOrder, PreOrder and PostOrder: provide stateless node traversal policies.
LevelOrder: selects an iterator that walks the level-order sequence cached by the tree.
*/
namespace traversal {
	template<class BSTreeVal>
	struct PreOrder {
		using node_pointer = typename BSTreeVal::node_pointer;

		[[nodiscard]] static node_pointer first(node_pointer node) {
			// Get the first pre-order node
			return node;
		}

		[[nodiscard]] static node_pointer last(node_pointer node) {
			// Get the last pre-order node
			return BSTreeVal::preorder_last(node);
		}

		[[nodiscard]] static node_pointer next(node_pointer node) noexcept {
			// Get the next pre-order node
			if (!node->left->isNil) {
				return node->left;
			}

			if (!node->right->isNil) {
				return node->right;
			}

			for (node_pointer currNode = node->parent;;) {
				if (currNode->isNil) { // Go from the last node to head for end()
					return currNode;
				}
				// Stop when going upwards from a left subtree whose parent has a right subtree
				if (node == currNode->left && !currNode->right->isNil) {
					return currNode->right;
				}
				node = std::exchange(currNode, currNode->parent);
			}
		}

		[[nodiscard]] static node_pointer prev(node_pointer node) noexcept {
			// Get the previous pre-order node
			if (node->isNil) { // Go back from end() to the last node in pre-order
				return BSTreeVal::preorder_last(node->parent);
			}
			// Go to the last node of the left sibling subtree, otherwise to parent (or head for end())
			const node_pointer parent = node->parent;
			if (parent->isNil || node == parent->left || parent->left->isNil) {
				return parent;
			}
			return BSTreeVal::preorder_last(parent->left);
		}
	};

	template<class BSTreeVal>
	struct InOrder {
		using node_pointer = typename BSTreeVal::node_pointer;

		[[nodiscard]] static node_pointer first(node_pointer node) {
			// Get the first in-order node
			return BSTreeVal::min(node);
		}

		[[nodiscard]] static node_pointer last(node_pointer node) {
			// Get the last in-order node
			return BSTreeVal::max(node);
		}

		[[nodiscard]] static node_pointer next(node_pointer node) noexcept {
			// Get the next in-order node
			if (node->right->isNil) {  // Climb upwards, look for right subtree
				for (node_pointer currNode = node->parent;;) {
					// Stop when reaching head or going upwards from a left subtree for the first time
					if (currNode->isNil || node != currNode->right) {
						return currNode; // Go from the rightmost node to head for end()
					}
					node = std::exchange(currNode, currNode->parent);
				}
			}
			return BSTreeVal::min(node->right);
		}

		[[nodiscard]] static node_pointer prev(node_pointer node) noexcept {
			// Get the previous in-order node
			if (node->isNil) { // Go back from end() to the rightmost node
				return node->right;
			}

			if (node->left->isNil) {
				for (node_pointer currNode = node->parent;;) {
					// Stop when reaching head or going upwards from a right subtree for the first time
					if (currNode->isNil || node != currNode->left) {
						return currNode;
					}
					node = std::exchange(currNode, currNode->parent);
				}
			}
			return BSTreeVal::max(node->left);
		}
	};

	template<class BSTreeVal>
	struct PostOrder {
		using node_pointer = typename BSTreeVal::node_pointer;

		[[nodiscard]] static node_pointer first(node_pointer node) {
			// Get the first post-order node
			return BSTreeVal::postorder_first(node);
		}

		[[nodiscard]] static node_pointer last(node_pointer node) {
			// Get the last post-order node
			return node;
		}

		[[nodiscard]] static node_pointer next(node_pointer node) noexcept {
			// Get the next post-order node
			const node_pointer parent = node->parent;
			if (parent->isNil || node == parent->right || parent->right->isNil) {
				return parent;
			}
			return BSTreeVal::postorder_first(parent->right);
		}

		[[nodiscard]] static node_pointer prev(node_pointer node) noexcept {
			// Get the previous post-order node
			if (node->isNil) { // Go back from end() to the root
				return node->parent;
			}

			if (!node->right->isNil) {
				return node->right;
			}

			if (!node->left->isNil) {
				return node->left;
			}

			for (node_pointer currNode = node->parent;;) {
				if (currNode->isNil) {
					return currNode;
				}
				// Stop when going upwards from a right subtree whose parent has a left subtree
				if (node == currNode->right && !currNode->left->isNil) {
					return currNode->left;
				}
				node = std::exchange(currNode, currNode->parent);
			}
		}
	};

	template<class BSTreeVal>
	struct LevelOrder {};
}

template<class SizeT, class NodePtr>
struct _BSTreeBfsCache {
	// Store the BFS sequence of a tree/subtree for level-order traversal
	using size_type		= SizeT;
	using node_pointer	= NodePtr;

	[[nodiscard]] node_pointer get_node(const size_type index) const noexcept {
		// End is represented by index == size(), including an empty sequence.
		return index >= nodes.size() ? head : nodes[index];
	}

	node_pointer head = nullptr; // Head sentinel, used for end() and to identify the tree/subtree

	DynamicArray<node_pointer> nodes; // Level order nodes sequence
};

template<
	class BSTreeVal,
	template<class> class Order = traversal::InOrder
>
class _BSTreeConstIterator {
private:
	using _NodePointer = typename BSTreeVal::node_pointer;

public:
	using traversal_order	= Order<BSTreeVal>;
	using iterator_concept	= std::bidirectional_iterator_tag;
	using iterator_category = std::bidirectional_iterator_tag;
	using value_type		= typename BSTreeVal::value_type;
	using difference_type	= typename BSTreeVal::difference_type;
	using pointer			= typename BSTreeVal::const_pointer;
	using reference			= typename BSTreeVal::const_reference;

	_BSTreeConstIterator() noexcept
		: _ptr() {}

	_BSTreeConstIterator(_NodePointer ptr) noexcept
		: _ptr(ptr) {}

	[[nodiscard]] reference operator*() const noexcept {
		return _ptr->value;
	}

	[[nodiscard]] pointer operator->() const noexcept {
		return static_cast<pointer>(std::addressof(**this));
	}

	_BSTreeConstIterator& operator++() noexcept {
		_ptr = traversal_order::next(_ptr);
		return *this;
	}

	_BSTreeConstIterator operator++(int) noexcept {
		_BSTreeConstIterator temp = *this;
		++(*this);
		return temp;
	}

	_BSTreeConstIterator& operator--() noexcept {
		_ptr = traversal_order::prev(_ptr);
		return *this;
	}

	_BSTreeConstIterator operator--(int) noexcept {
		_BSTreeConstIterator temp = *this;
		--(*this);
		return temp;
	}

	[[nodiscard]] bool operator==(const _BSTreeConstIterator& other) const noexcept {
		return _ptr == other._ptr;
	}

	[[nodiscard]] _NodePointer get_node() const noexcept {
		return _ptr;
	}

	/*
	Disallow rebinding to LevelOrder.
	The LevelOrder iterator is a different iterator type that requires a cache pointer, which cannot be
	constructed from a node pointer alone.
	The opposite rebinding direction is allowed.
	*/
	template<template<class> class NewOrder>
	[[nodiscard]] _BSTreeConstIterator<BSTreeVal, NewOrder> rebind() const noexcept
		requires (!std::same_as<NewOrder<BSTreeVal>, traversal::LevelOrder<BSTreeVal>>)
	{
		// Rebind self to a new traversal order, preserving the current node pointer.
		return _BSTreeConstIterator<BSTreeVal, NewOrder>(_ptr);
	}

private:
	_NodePointer _ptr;
};

/*
Level-order iterator: an index into a cache that it borrows (_BSTreeBfsCache).
	- Full-tree traversal borrows the cache owned by the tree.
	- Subtree traversal borrows the cache owned by its corresponding tree view (BfsTreeView).

Increment and decrement operations are O(1).
Copying the iterator is trivial.

Structural changes invalidate these iterators.
*/
template<class BSTreeVal>
class _BSTreeConstIterator<BSTreeVal, traversal::LevelOrder> {
private:
	using _State		= typename BSTreeVal::bfs_cache;
	using _SizeType		= typename BSTreeVal::size_type;
	using _NodePointer	= typename BSTreeVal::node_pointer;

public:
	using traversal_order	= traversal::LevelOrder<BSTreeVal>;
	using iterator_concept	= std::bidirectional_iterator_tag;
	using iterator_category = std::bidirectional_iterator_tag;
	using value_type		= typename BSTreeVal::value_type;
	using difference_type	= typename BSTreeVal::difference_type;
	using pointer			= typename BSTreeVal::const_pointer;
	using reference			= typename BSTreeVal::const_reference;

	_BSTreeConstIterator() noexcept = default;

	_BSTreeConstIterator(const _State* cache, const _SizeType index) noexcept
		: _state(cache), _index(index) {}

	[[nodiscard]] reference operator*() const noexcept {
		return this->get_node()->value;
	}

	[[nodiscard]] pointer operator->() const noexcept {
		return static_cast<pointer>(std::addressof(**this));
	}

	_BSTreeConstIterator& operator++() noexcept {
		++_index;
		return *this;
	}

	_BSTreeConstIterator operator++(int) noexcept {
		_BSTreeConstIterator temp = *this;
		++(*this);
		return temp;
	}

	_BSTreeConstIterator& operator--() noexcept {
		--_index;
		return *this;
	}

	_BSTreeConstIterator operator--(int) noexcept {
		_BSTreeConstIterator temp = *this;
		--(*this);
		return temp;
	}

	[[nodiscard]] bool operator==(const _BSTreeConstIterator& other) const noexcept {
		if (_state == other._state) {
			return _index == other._index;
		}

		if (!_state || !other._state) {
			return false;
		}
		// Separate views may describe the same sequence, but overlapping subtrees have different successors.
		return _index == other._index &&
			_state->head == other._state->head &&
			_state->get_node(0) == other._state->get_node(0);
	}

	[[nodiscard]] _NodePointer get_node() const noexcept {
		return _state ? _state->get_node(_index) : nullptr;
	}

	template<template<class> class NewOrder>
	[[nodiscard]] _BSTreeConstIterator<BSTreeVal, NewOrder> rebind() const noexcept {
		if constexpr (std::same_as<NewOrder<BSTreeVal>, traversal_order>) {
			return *this;
		}
		else {
			return _BSTreeConstIterator<BSTreeVal, NewOrder>(this->get_node());
		}
	}

private:
	const _State* _state = nullptr;

	_SizeType _index = 0;
};

template<
	class BSTreeVal,
	template<class> class Order = traversal::InOrder
>
class _BSTreeIterator : public _BSTreeConstIterator<BSTreeVal, Order> {
private:
	using _BaseIter = _BSTreeConstIterator<BSTreeVal, Order>;
	using _BaseIter::_BaseIter;

public:
	using traversal_order	= Order<BSTreeVal>;
	using iterator_concept	= std::bidirectional_iterator_tag;
	using iterator_category = std::bidirectional_iterator_tag;
	using value_type		= typename BSTreeVal::value_type;
	using difference_type	= typename BSTreeVal::difference_type;
	using pointer			= typename BSTreeVal::pointer;
	using reference			= typename BSTreeVal::reference;

	[[nodiscard]] reference operator*() const noexcept {
		return const_cast<reference>(_BaseIter::operator*());
	}

	[[nodiscard]] pointer operator->() const noexcept {
		return static_cast<pointer>(std::addressof(**this));
	}

	_BSTreeIterator& operator++() noexcept {
		_BaseIter::operator++();
		return *this;
	}

	_BSTreeIterator operator++(int) noexcept {
		_BSTreeIterator temp = *this;
		_BaseIter::operator++();
		return temp;
	}

	_BSTreeIterator& operator--() noexcept {
		_BaseIter::operator--();
		return *this;
	}

	_BSTreeIterator operator--(int) noexcept {
		_BSTreeIterator temp = *this;
		_BaseIter::operator--();
		return temp;
	}

	template<template<class> class NewOrder>
	[[nodiscard]] _BSTreeIterator<BSTreeVal, NewOrder> rebind() const noexcept
		requires (!std::same_as<NewOrder<BSTreeVal>, traversal::LevelOrder<BSTreeVal>> ||
			std::same_as<NewOrder<BSTreeVal>, traversal_order>)
	{
		if constexpr (std::same_as<NewOrder<BSTreeVal>, traversal_order>) {
			return *this;
		}
		else {
			return _BSTreeIterator<BSTreeVal, NewOrder>(this->get_node());
		}
	}
};

template<class Iter, class ConstIter>
class TreeView : public std::ranges::view_interface<TreeView<Iter, ConstIter>> {
	/*
	Provide an interface for tree/subtree traversal in a specific order.

	Iterators are invalidated after any structural changes to the tree,
	which includes any operations that may require rebalancing.
	The only exception to this is modifying the mapped values of a node
	that stores a key-value pair.

	TreeView is compatible with range-based for loops and STL algorithms.
	*/
public:
	using iterator			= Iter;
	using const_iterator	= ConstIter;

	using reverse_iterator			= std::reverse_iterator<iterator>;
	using const_reverse_iterator	= std::reverse_iterator<const_iterator>;

private:
	template<class, template<class...> class>
	friend class _BSTree;

	template<class, class, class>
	friend class BfsTreeView;

	TreeView(iterator root, iterator first, iterator last) noexcept
		: _root(root), _first(first), _last(last) {}

public:
	TreeView() noexcept = default;

	TreeView(const TreeView&)				= delete;
	TreeView& operator=(const TreeView&)	= delete;

	TreeView(TreeView&& other) noexcept
		: _root(std::exchange(other._root, iterator{})),
		  _first(std::exchange(other._first, iterator{})),
		  _last(std::exchange(other._last, iterator{})) {}

	TreeView& operator=(TreeView&& other) noexcept {
		if (this != std::addressof(other)) {
			_root	= std::exchange(other._root, iterator{});
			_first	= std::exchange(other._first, iterator{});
			_last	= std::exchange(other._last, iterator{});
		}
		return *this;
	}

	void release() noexcept {
		_root	= iterator{};
		_first	= iterator{};
		_last	= iterator{};
	}

	[[nodiscard]] iterator root() noexcept {
		return _root;
	}

	[[nodiscard]] const_iterator root() const noexcept {
		return const_iterator(_root);
	}

	[[nodiscard]] iterator begin() noexcept {
		return _first;
	}

	[[nodiscard]] const_iterator begin() const noexcept {
		return const_iterator(_first);
	}

	[[nodiscard]] iterator end() noexcept {
		return _last;
	}

	[[nodiscard]] const_iterator end() const noexcept {
		return const_iterator(_last);
	}

	[[nodiscard]] const_iterator cbegin() const noexcept {
		return this->begin();
	}

	[[nodiscard]] const_iterator cend() const noexcept {
		return this->end();
	}

	[[nodiscard]] reverse_iterator rbegin() noexcept {
		return reverse_iterator(this->end());
	}

	[[nodiscard]] const_reverse_iterator rbegin() const noexcept {
		return const_reverse_iterator(this->end());
	}

	[[nodiscard]] reverse_iterator rend() noexcept {
		return reverse_iterator(this->begin());
	}

	[[nodiscard]] const_reverse_iterator rend() const noexcept {
		return const_reverse_iterator(this->begin());
	}

	[[nodiscard]] const_reverse_iterator crbegin() const noexcept {
		return this->rbegin();
	}

	[[nodiscard]] const_reverse_iterator crend() const noexcept {
		return this->rend();
	}

	[[nodiscard]] bool is_empty() const noexcept {
		return _first == _last;
	}

private:
	iterator _root{};	// Root of tree/subtree
	iterator _first{};	// First node in traversal order
	iterator _last{};	// Past-the-end node
};

/*
A subtree view owns a separate sequence that its iterators borrow.
An entire tree view owns nothing, its iterators borrow directly from the tree's cache.
Invalidating the tree's cache frees the full-tree sequence immediately.
*/
template<class Iter, class ConstIter, class StateT>
class BfsTreeView : private TreeView<Iter, ConstIter>, public std::ranges::view_base {
private:
	using _BaseView = TreeView<Iter, ConstIter>;

public:
	using typename _BaseView::iterator;
	using typename _BaseView::const_iterator;
	using typename _BaseView::reverse_iterator;
	using typename _BaseView::const_reverse_iterator;

private:
	template<class, template<class...> class>
	friend class _BSTree;

	BfsTreeView(Iter root, Iter first, Iter last, std::shared_ptr<const StateT> cache) noexcept
		: _BaseView(root, first, last), _state(std::move(cache)) {}

public:
	BfsTreeView() noexcept = default;

	BfsTreeView(const BfsTreeView&)				= delete;
	BfsTreeView& operator=(const BfsTreeView&)	= delete;

	BfsTreeView(BfsTreeView&& other) noexcept
		: _BaseView(std::move(other)), _state(std::move(other._state)) {}

	BfsTreeView& operator=(BfsTreeView&& other) noexcept {
		if (this != std::addressof(other)) {
			_BaseView::operator=(std::move(other));
			_state = std::move(other._state);
		}
		return *this;
	}

	void release() noexcept {
		_BaseView::release();
		_state.reset();
	}

	using _BaseView::root;
	using _BaseView::begin;
	using _BaseView::end;
	using _BaseView::cbegin;
	using _BaseView::cend;
	using _BaseView::rbegin;
	using _BaseView::rend;
	using _BaseView::crbegin;
	using _BaseView::crend;
	using _BaseView::is_empty;

private:
	std::shared_ptr<const StateT> _state;
};

enum class _NodeChild {
	LEFT,
	RIGHT,
	UNUSED
};

template<class NodePtr>
struct _NodeLocation {
	NodePtr		parent;	// Parent node under which new node will be inserted
	_NodeChild	child;	// Whether to insert as left or right child
};

template<class NodePtr>
struct _NodeFindResult {
	_NodeLocation<NodePtr>	location;	// Location to insert new node
	NodePtr					bound;		// Lower bound of the find result, used for duplicate checking
};

template<class NodePtr>
struct _NodeFindHintResult {
	_NodeLocation<NodePtr>	location;	// Location to insert new node
	bool					isDuplicate;
};

template<class ValueT, class Derived>
struct _BSTreeNode {
	using node_pointer	= Derived*;
	using value_type	= ValueT;

	_BSTreeNode() = default;

	_BSTreeNode(const _BSTreeNode&)				= delete;
	_BSTreeNode& operator=(const _BSTreeNode&)	= delete;

	[[nodiscard]] static node_pointer construct_head() {
		// Construct empty head sentinel with no value
		const auto newHead = static_cast<node_pointer>(memory::allocate(1, sizeof(Derived)));
		memory::construct_at(std::addressof(newHead->left), newHead);
		memory::construct_at(std::addressof(newHead->right), newHead);
		memory::construct_at(std::addressof(newHead->parent), newHead);
		newHead->isNil = true;
		return newHead;
	}

	template<class... Args>
	[[nodiscard]] static node_pointer construct_node(node_pointer head, Args&&... args) {
		// Construct node with value from args
		memory::_NodeAllocateGuard<Derived> guard;
		guard.allocate();
		memory::construct_at(std::addressof(guard.node->value), std::forward<Args>(args)...);
		memory::construct_at(std::addressof(guard.node->left), head);
		memory::construct_at(std::addressof(guard.node->right), head);
		memory::construct_at(std::addressof(guard.node->parent), head);
		guard.node->isNil = false;
		return guard.release();
	}

	static void free_empty_node(node_pointer node) noexcept {
		// Destroy pointer members and deallocate node memory
		memory::destruct_at(std::addressof(node->left));
		memory::destruct_at(std::addressof(node->right));
		memory::destruct_at(std::addressof(node->parent));
		memory::deallocate(node, sizeof(Derived));
	}

	static void free_node(node_pointer node) noexcept {
		// Destroy entire node, along with its value
		memory::destruct_at(std::addressof(node->value));
		free_empty_node(node);
	}

	void replace_child(node_pointer oldChild, node_pointer newChild) noexcept {
		// If oldChild and *this are parent and child, replace oldChild with newChild
		if (isNil) {
			parent = newChild;
		}
		else if (oldChild == left) {
			left = newChild;
		}
		else if (oldChild == right) {
			right = newChild;
		}
		else {
			return;
		}

		if (!newChild->isNil) {
			newChild->parent = oldChild->parent;
		}
	}

	node_pointer left;		// Left child
	node_pointer right;		// Right child
	node_pointer parent;	// Parent node

	value_type	value;

	bool isNil; // 1 byte boolean, whether node is head sentinel or child of leaf nodes
};

template<
	class ValueT,
	class SizeT,
	class DiffT,
	class Ptr,
	class ConstPtr,
	class Ref,
	class ConstRef,
	class NodeT
>
class _BSTreeCore {
public:
	using node_type		= NodeT;
	using node_pointer	= typename NodeT::node_pointer;

	using value_type		= ValueT;
	using size_type			= SizeT;
	using difference_type	= DiffT;
	using pointer			= Ptr;
	using const_pointer		= ConstPtr;
	using reference			= Ref;
	using const_reference	= ConstRef;

	using bfs_cache = _BSTreeBfsCache<size_type, node_pointer>;

public:
	_BSTreeCore() noexcept
		: head(), size(0) {}

	[[nodiscard]] static node_pointer min(node_pointer node)  noexcept {
		// Get the leftmost node in subtree at node
		while (!node->left->isNil) {
			node = node->left;
		}
		return node;
	}

	[[nodiscard]] static node_pointer max(node_pointer node)  noexcept {
		// Get the rightmost node in subtree at node
		while (!node->right->isNil) {
			node = node->right;
		}
		return node;
	}

	[[nodiscard]] static node_pointer preorder_last(node_pointer node) noexcept {
		/*
		Get the last node in pre-order traversal of subtree at node.
		In a balanced BST, this operation takes O(log(N)), while in a non-balanced BST, it takes O(h).
		*/
		while (true) {
			if (!node->right->isNil) { // Prioritize right subtree
				node = node->right;
			}
			else if (!node->left->isNil) {
				node = node->left;
			}
			else {
				return node;
			}
		}
	}

	[[nodiscard]] static node_pointer postorder_first(node_pointer node) noexcept {
		// Get the first node in post-order traversal of subtree at node
		while (true) {
			if (!node->left->isNil) { // Prioritize left subtree
				node = node->left;
			}
			else if (!node->right->isNil) {
				node = node->right;
			}
			else {
				return node;
			}
		}
	}

	void rotate_left(node_pointer oldRoot) noexcept {
		// Perform counter-clockwise rotation on subtree at oldRoot
		const node_pointer parent	= oldRoot->parent;
		const node_pointer newRoot	= oldRoot->right;
		const node_pointer child	= newRoot->left;

		parent->replace_child(oldRoot, newRoot);

		oldRoot->parent = newRoot;
		oldRoot->right	= child;
		newRoot->left	= oldRoot;

		if (!child->isNil) {
			child->parent = oldRoot;
		}
	}

	void rotate_right(node_pointer oldRoot) noexcept {
		// Perform clockwise rotation on subtree at oldRoot
		const node_pointer parent	= oldRoot->parent;
		const node_pointer newRoot	= oldRoot->left;
		const node_pointer child	= newRoot->right;

		parent->replace_child(oldRoot, newRoot);

		oldRoot->parent = newRoot;
		oldRoot->left	= child;
		newRoot->right	= oldRoot;

		if (!child->isNil) { // Reattach newRoot's right child to oldRoot
			child->parent = oldRoot;
		}
	}

	void clear_subtree(node_pointer node) noexcept {
		// Free all nodes recursively, excluding head sentinel
		while (!node->isNil) {
			this->clear_subtree(node->right);
			node_type::free_node(std::exchange(node, node->left));
		}
	}

	void clear() noexcept {
		// Free all nodes
		this->invalidate_bfs_cache();
		this->clear_subtree(head->parent);
		node_type::free_empty_node(head);
	}

	void swap(_BSTreeCore& other) noexcept {
		// Cached sequences refer to nodes that are about to change owner
		this->invalidate_bfs_cache();
		other.invalidate_bfs_cache();

		using std::swap;
		swap(head, other.head);
		swap(size, other.size);
	}

	void invalidate_bfs_cache() noexcept {
		// Free the cached BFS sequence, invalidating all views and iterators that borrow it
		_bfsCache.reset();
	}

	[[nodiscard]] const bfs_cache* get_bfs_cache() const {
		// Get the BFS sequence of the entire tree, built on first access
		if (!_bfsCache) {
			_bfsCache = this->build_bfs_cache(head->parent);
		}
		return _bfsCache.get();
	}

	[[nodiscard]] std::unique_ptr<bfs_cache> build_bfs_cache(node_pointer root) const {
		/*
		Build the level-order sequence of the subtree at root.
		Let k be the number of nodes in the subtree:
			- Time complexity:	O(k)
			- Space complexity: O(k)

		The sequence is complete before it is returned, so an allocation failure leaves the tree and its current cache intact.
		*/
		auto newState = std::make_unique<bfs_cache>();

		newState->head = head;
		if (!root->isNil) {
			auto& nodes = newState->nodes;
			if (root == head->parent) { // Entire tree
				nodes.reserve(size);
			}

			nodes.push_back(root);
			for (size_type index = 0; index < nodes.size(); ++index) {
				const node_pointer node = nodes[index];
				if (!node->left->isNil) {
					nodes.push_back(node->left);
				}
				if (!node->right->isNil) {
					nodes.push_back(node->right);
				}
			}
		}
		return newState;
	}

	/*
		Sentinel node, serving as end() node.
		All leaf nodes' children point back to head instead of nullptr, forming a closed structure.

		head->left:		points to the leftmost node (min node)
		head->right:	points to the rightmost node (max node)
		head->parent:	points to the actual root node
	*/
	node_pointer	head;
	size_type		size;

private:
	// Lazy full-tree cache initialization is not synchronized; concurrent cold-cache access requires synchronization
	mutable std::unique_ptr<bfs_cache> _bfsCache;
};

template<class NodeT>
struct _BSTreeTempNodeGuard {
	// Guard for temporary node construction failure
	using node_type		= NodeT;
	using node_pointer	= typename node_type::node_pointer;

	template<class... Args>
	_BSTreeTempNodeGuard(node_pointer head, Args&&... args)
		: node(node_type::construct_node(head, std::forward<Args>(args)...)) {}

	_BSTreeTempNodeGuard(const _BSTreeTempNodeGuard&)				= delete;
	_BSTreeTempNodeGuard& operator=(const _BSTreeTempNodeGuard&)	= delete;

	~_BSTreeTempNodeGuard() {
		if (node) {
			node_type::free_node(node);
		}
	}

	node_pointer release() noexcept {
		return std::exchange(node, nullptr);
	}

	node_pointer node;
};

template<class BSTreeVal>
struct _TreeConstructGuard {
	// Guard for tree construction failure
	using node_type = typename BSTreeVal::node_type;

	_TreeConstructGuard(BSTreeVal* ptr)
		: ptr(ptr) {
		this->ptr->head = node_type::construct_head();
	}

	_TreeConstructGuard(const _TreeConstructGuard&)				= delete;
	_TreeConstructGuard& operator=(const _TreeConstructGuard&)	= delete;

	~_TreeConstructGuard() noexcept {
		if (ptr) {
			ptr->clear();
		}
	}

	void release() noexcept {
		ptr = nullptr;
	}

	BSTreeVal* ptr;
};

template<class BSTreeVal>
struct _SubtreeCopyGuard {
	// Guard for tree copy failure
	using node_pointer = typename BSTreeVal::node_pointer;

	_SubtreeCopyGuard(BSTreeVal* ptr, node_pointer newRoot)
		: ptr(ptr), newRoot(newRoot) {}

	_SubtreeCopyGuard(const _SubtreeCopyGuard&)				= delete;
	_SubtreeCopyGuard& operator=(const _SubtreeCopyGuard&)	= delete;

	~_SubtreeCopyGuard() noexcept {
		if (ptr) {
			ptr->clear_subtree(newRoot);
		}
	}

	void release() noexcept {
		ptr = nullptr;
	}

	BSTreeVal*		ptr;
	node_pointer	newRoot;
};

template<class Traits, template<class...> class BSTreeVal>
class _BSTree {
protected:
	static constexpr bool _isMulti	= Traits::isMulti;
	static constexpr bool _isMap	= Traits::isMap;

	enum class _CopyStrategy : bool {
		Copy,
		Move
	};

	using _NodeType		= typename Traits::node_type;
	using _NodePointer	= typename Traits::node_pointer;

public:
	using key_type		= typename Traits::key_type;
	using key_compare	= typename Traits::key_compare;
	using value_compare = typename Traits::value_compare;

	using value_type		= typename Traits::value_type;
	using size_type			= std::size_t;
	using difference_type	= std::ptrdiff_t;
	using pointer			= std::conditional_t<_isMap, value_type*, const value_type*>;
	using const_pointer		= const value_type*;
	using reference			= std::conditional_t<_isMap, value_type&, const value_type&>;
	using const_reference	= const value_type&;

protected:
	using _MyVal = BSTreeVal<
		value_type,
		size_type,
		difference_type,
		pointer,
		const_pointer,
		reference,
		const_reference,
		_NodeType
	>;

public:
	template<template<class> class Order>
	using iterator_for = std::conditional_t<
		_isMap,
		_BSTreeIterator<_MyVal, Order>,
		_BSTreeConstIterator<_MyVal, Order>
	>;

	template<template<class> class Order>
	using const_iterator_for = _BSTreeConstIterator<_MyVal, Order>;

	template<template<class> class Order>
	using reverse_iterator_for = std::reverse_iterator<iterator_for<Order>>;

	template<template<class> class Order>
	using const_reverse_iterator_for = std::reverse_iterator<const_iterator_for<Order>>;

	using iterator			= iterator_for<traversal::InOrder>;
	using const_iterator	= const_iterator_for<traversal::InOrder>;

	using reverse_iterator			= std::reverse_iterator<iterator>;
	using const_reverse_iterator	= std::reverse_iterator<const_iterator>;

	using node_handle			= typename Traits::node_handle;
	using insert_return_type	= _InsertReturnType<iterator, node_handle>;

public:
	_BSTree()
		: _data(), _comp() {
		_data.head = _NodeType::construct_head();
	}

	explicit _BSTree(const key_compare& comp)
		: _data(), _comp(comp) {
		_data.head = _NodeType::construct_head();
	}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	_BSTree(It first, Se last)
		: _BSTree() {
		this->insert(std::move(first), std::move(last));
	}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	_BSTree(It first, Se last, const key_compare& comp)
		: _BSTree(comp) {
		this->insert(std::move(first), std::move(last));
	}

	_BSTree(std::initializer_list<value_type> initList)
		: _BSTree() {
		this->insert(initList.begin(), initList.end());
	}

	_BSTree(std::initializer_list<value_type> initList, const key_compare& comp)
		: _BSTree(comp) {
		this->insert(initList.begin(), initList.end());
	}

	_BSTree(const _BSTree& other)
		: _data(), _comp(other._comp) {
		_TreeConstructGuard<_MyVal> guard(std::addressof(_data));
		this->_copy<_CopyStrategy::Copy>(other);
		guard.release();
	}

	_BSTree(_BSTree&& other)
		: _data(), _comp(other._comp) { // Intentionally copy _comp
		_data.head = _NodeType::construct_head();
		_data.swap(other._data);
	}

	~_BSTree() noexcept {
		_data.clear();
	}

	_BSTree& operator=(const _BSTree& other) {
		if (this != std::addressof(other)) {
			this->clear();

			_comp = other._comp;
			this->_copy<_CopyStrategy::Copy>(other);
		}
		return *this;
	}

	_BSTree& operator=(_BSTree&& other) noexcept(std::is_nothrow_move_assignable_v<key_compare>) {
		if (this != std::addressof(other)) {
			this->clear();

			_comp = other._comp;
			_data.swap(other._data);
		}
		return *this;
	}

	_BSTree& operator=(std::initializer_list<value_type> initList) {
		this->clear();
		this->insert(initList);
		return *this;
	}

	// Iterators for different traversal orders
	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] iterator_for<Order> root()
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		if constexpr (std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>) {
			return this->begin<Order>();
		}
		else {
			return iterator_for<Order>(_data.head->parent);
		}
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> root() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		if constexpr (std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>) {
			return this->begin<Order>();
		}
		else {
			return const_iterator_for<Order>(_data.head->parent);
		}
	}

	/*
	In the full-tree traversal context, traversal order does not affect the position of the iterator, it only
	determines the iterator type and its traversal steps.
	The following expressions return equivalent iterators (pointing to the same node):
		tree.end<traversal::PreOrder>();
		tree.end<traversal::InOrder>().rebind<traversal::PreOrder>();
	or
		tree.root(); // InOrder by default
		tree.root<traversal::PostOrder>().rebind<traversal::InOrder>();

	However, begin()/cbegin(), rend()/crend()) are exceptions to this.
	begin() selects the starting node for the requested order:
		- In-order: the leftmost node.
		- Pre-order: the root node.
		- Post-order: the leftmost leaf node.

	rebind() preserves the current node; it does not move to the beginning of the new traversal order:
		tree.begin<traversal::PreOrder>();								// Starts at the root.

		tree.begin<traversal::InOrder>().rebind<traversal::PreOrder>(); // Stays at the leftmost node.

	These expressions need not point to the same node.
	*/
	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] iterator_for<Order> begin()
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return this->_make_begin<iterator_for<Order>>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> begin() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return _make_begin<const_iterator_for<Order>>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] iterator_for<Order> end()
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return _make_end<iterator_for<Order>>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> end() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return _make_end<const_iterator_for<Order>>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> cbegin() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return this->begin<Order>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> cend() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return this->end<Order>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] reverse_iterator_for<Order> rbegin()
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return reverse_iterator_for<Order>(this->end<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> rbegin() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return const_reverse_iterator_for<Order>(this->end<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] reverse_iterator_for<Order> rend()
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return reverse_iterator_for<Order>(this->begin<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> rend() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return const_reverse_iterator_for<Order>(this->begin<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> crbegin() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return this->rbegin<Order>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> crend() const
		noexcept(!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		return this->rend<Order>();
	}

	// TreeView for different traversal orders
	[[nodiscard]] auto preorder() & noexcept {
		return this->_make_view<traversal::PreOrder>(_data.head->parent);
	}

	[[nodiscard]] auto preorder() const& noexcept {
		return this->_make_view<traversal::PreOrder>(_data.head->parent);
	}

	void preorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto preorder(const_iterator_for<Order> where) & noexcept {
		return this->_make_view<traversal::PreOrder>(where.get_node());
	}

	template<template<class> class Order>
	[[nodiscard]] auto preorder(const_iterator_for<Order> where) const& noexcept {
		return this->_make_view<traversal::PreOrder>(where.get_node());
	}

	template<template<class> class Order>
	void preorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] auto inorder() & noexcept {
		return this->_make_view<traversal::InOrder>(_data.head->parent);
	}

	[[nodiscard]] auto inorder() const& noexcept {
		return this->_make_view<traversal::InOrder>(_data.head->parent);
	}

	void inorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto inorder(const_iterator_for<Order> where) & noexcept {
		return this->_make_view<traversal::InOrder>(where.get_node());
	}

	template<template<class> class Order>
	[[nodiscard]] auto inorder(const_iterator_for<Order> where) const& noexcept {
		return this->_make_view<traversal::InOrder>(where.get_node());
	}

	template<template<class> class Order>
	void inorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] auto postorder() & noexcept {
		return this->_make_view<traversal::PostOrder>(_data.head->parent);
	}

	[[nodiscard]] auto postorder() const& noexcept {
		return this->_make_view<traversal::PostOrder>(_data.head->parent);
	}

	void postorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto postorder(const_iterator_for<Order> where) & noexcept {
		return this->_make_view<traversal::PostOrder>(where.get_node());
	}

	template<template<class> class Order>
	[[nodiscard]] auto postorder(const_iterator_for<Order> where) const& noexcept {
		return this->_make_view<traversal::PostOrder>(where.get_node());
	}

	template<template<class> class Order>
	void postorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] auto levelorder() & {
		return this->_make_view<traversal::LevelOrder>(_data.head->parent);
	}

	[[nodiscard]] auto levelorder() const& {
		return this->_make_view<traversal::LevelOrder>(_data.head->parent);
	}

	void levelorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto levelorder(const_iterator_for<Order> where) & {
		return this->_make_view<traversal::LevelOrder>(where.get_node());
	}

	template<template<class> class Order>
	[[nodiscard]] auto levelorder(const_iterator_for<Order> where) const& {
		return this->_make_view<traversal::LevelOrder>(where.get_node());
	}

	template<template<class> class Order>
	void levelorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] reference min() noexcept {
		return _data.head->left->value;
	}

	[[nodiscard]] const_reference min() const noexcept {
		return _data.head->left->value;
	}

	[[nodiscard]] reference max() noexcept {
		return _data.head->right->value;
	}

	[[nodiscard]] const_reference max() const noexcept {
		return _data.head->right->value;
	}

	[[nodiscard]] bool is_empty() const noexcept {
		return _data.size == 0;
	}

	[[nodiscard]] size_type size() const noexcept {
		return _data.size;
	}

	[[nodiscard]] size_type max_size() const noexcept {
		return std::min(
			static_cast<size_type>(std::numeric_limits<difference_type>::max()),
			static_cast<size_type>(-1) / sizeof(_NodeType)
		);
	}

	[[nodiscard]] key_compare key_comp() const {
		return _comp;
	}

	[[nodiscard]] value_compare value_comp() const {
		return value_compare(this->key_comp());
	}

	template<class... Args>
	std::pair<iterator, bool> emplace(Args&&... args) {
		// Insert by perfectly forwarding args
		const auto result = this->_emplace(std::forward<Args>(args)...);
		return { iterator(result.first), result.second };
	}

	template<class... Args>
	iterator emplace_hint(const_iterator hint, Args&&... args) {
		// Insert with hint by perfectly forwarding args
		return iterator(this->_emplace_hint(hint.get_node(), std::forward<Args>(args)...));
	}

	std::pair<iterator, bool> insert(const value_type& val)
		requires (!_isMulti)
	{
		// Insert by copying val
		const auto result = this->_emplace(val);
		return { iterator(result.first), result.second };
	}

	iterator insert(const value_type& val)
		requires (_isMulti)
	{
		// Insert by copying val
		return iterator(this->emplace(val).first);
	}

	std::pair<iterator, bool> insert(value_type&& val)
		requires (!_isMulti)
	{
		// Insert by moving val
		const auto result = this->_emplace(std::move(val));
		return { iterator(result.first), result.second };
	}

	iterator insert(value_type&& val)
		requires (_isMulti)
	{
		// Insert by moving val
		return iterator(this->emplace(std::move(val)).first);
	}

	iterator insert(const_iterator hint, const value_type& val) {
		// Insert with hint by copying val
		return iterator(this->_emplace_hint(hint.get_node(), val));
	}

	iterator insert(const_iterator hint, value_type&& val) {
		// Insert with hint by moving val
		return iterator(this->_emplace_hint(hint.get_node(), std::move(val)));
	}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	void insert(It first, const Se last) {
		// Insert range [first, last)
		for (; first != last; ++first) {
			this->_emplace_hint(_data.head, *first);
		}
	}

	void insert(std::initializer_list<value_type> initList) {
		// Insert initList
		this->insert(initList.begin(), initList.end());
	}

	auto insert(node_handle&& handle) {
		// Insert node from handle
		if (handle.is_empty()) {
			if constexpr (_isMulti) {
				return this->end();
			}
			else {
				return insert_return_type{ this->end(), false, node_handle{} };
			}
		}

		const auto node = handle.get_pointer();
		const auto& key = Traits::key_from_node(node->value);

		_NodeFindResult<_NodePointer> result;
		if constexpr (_isMulti) {
			result = this->_find_upper_bound(key);
		}
		else {
			result = this->_find_lower_bound(key);
			if (this->_is_lower_bound_duplicate(result.bound, key)) {
				return insert_return_type{ iterator(result.bound), false, std::move(handle) };
			}
		}

		this->_check_max_size();

		node->left	= _data.head;
		node->right = _data.head;

		const auto inserted = _data.insert(result.location, handle._release());
		if constexpr (_isMulti) {
			return iterator(inserted);
		}
		else {
			return insert_return_type{ iterator(inserted), true, std::move(handle) };
		}
	}

	iterator insert(const_iterator hint, node_handle&& handle) {
		// Insert node from handle with hint
		if (handle.is_empty()) {
			return this->end();
		}

		const auto node = handle.get_pointer();
		const auto& key = Traits::key_from_node(node->value);
		const auto result = this->_find_hint(hint.get_node(), key);
		if (result.isDuplicate) {
			return iterator(result.location.parent);
		}

		this->_check_max_size();

		node->left	= _data.head;
		node->right = _data.head;
		return iterator(_data.insert(result.location, handle._release()));
	}

	iterator erase(iterator where) noexcept
		requires (_isMap)
	{
		// Erase element at where
		return iterator(this->_erase(where));
	}

	iterator erase(const_iterator where) noexcept {
		// Erase element at where
		return iterator(this->_erase(where));
	}

	iterator erase(const_iterator first, const_iterator last) noexcept {
		// Erase range [first, last)
		return iterator(this->_erase(first, last));
	}

	size_type erase(const key_type& key)
		noexcept(noexcept(this->_equal_range(key)))
	{
		// Erase all elements matching key
		return this->_erase(this->_equal_range(key));
	}

	template<class KeyT, class Comp = key_compare>
		requires requires {
		typename Comp::is_transparent;
		requires !concepts::implicitly_convertible_to<KeyT, const_iterator>;
		requires !concepts::implicitly_convertible_to<KeyT, iterator>;
	}
	size_type erase(KeyT&& key)
		noexcept(noexcept(this->_equal_range(key)))
	{
		// Erase all elements equivalent to key
		return this->_erase(this->_equal_range(key));
	}

	void clear() noexcept {
		// Erase all elements
		_data.invalidate_bfs_cache();
		_data.clear_subtree(_data.head->parent);

		_data.head->left	= _data.head;
		_data.head->right	= _data.head;
		_data.head->parent	= _data.head;
		_data.size			= 0;
	}

	void swap(_BSTree& other) noexcept(std::is_nothrow_swappable_v<key_compare>) {
		// Swap with other
		using std::swap;
		if (this != std::addressof(other)) {
			_data.swap(other._data);
			swap(_comp, other._comp);
		}
	}

	[[nodiscard]] iterator find(const key_type& key) {
		// Find the first element matching key
		return iterator(this->_find(key));
	}

	[[nodiscard]] const_iterator find(const key_type& key) const {
		// Find the first element matching key
		return const_iterator(this->_find(key));
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] iterator find(const KeyT& key) {
		// Find the first element equivalent to key
		return iterator(this->_find(key));
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] const_iterator find(const KeyT& key) const {
		// Find the first element equivalent to key
		return const_iterator(this->_find(key));
	}

	[[nodiscard]] bool contains(const key_type& key) const {
		// Check if tree contains element matching key
		return this->_is_lower_bound_duplicate(this->_find_lower_bound(key).bound, key);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] bool contains(const KeyT& key) const {
		// Check if tree contains element equivalent to key
		return this->_is_lower_bound_duplicate(this->_find_lower_bound(key).bound, key);
	}

	[[nodiscard]] size_type count(const key_type& key) const {
		// Count all elements matching key
		if constexpr (_isMulti) {
			const auto result = this->_equal_range(key);
			return static_cast<size_type>(std::distance(const_iterator(result.first), const_iterator(result.second)));
		}
		else {
			return this->_is_lower_bound_duplicate(this->_find_lower_bound(key).bound, key);
		}
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] size_type count(const KeyT& key) const {
		// Count all elements equivalent to key
		const auto result = this->_equal_range(key);
		return static_cast<size_type>(std::distance(const_iterator(result.first), const_iterator(result.second)));
	}

	template<template<class> class Order>
	[[nodiscard]] size_type count_subtree(const_iterator_for<Order> where) const
		requires (!std::same_as<Order<_MyVal>, traversal::LevelOrder<_MyVal>>)
	{
		// Count the number of nodes of subtree at where
		const auto view = this->_make_view<Order>(where.get_node());
		return std::ranges::distance(view.begin(), view.end());
	}

	[[nodiscard]] size_type count_subtree(const_iterator_for<traversal::LevelOrder> where) const
	{
		// Count the number of nodes of subtree at where
		const auto root = where.get_node();
		if (root->isNil) {
			return 0;
		}

		if (root == _data.head->parent) {
			return _data.size;
		}

		const auto cache = _data.build_bfs_cache(root);
		return cache->nodes.size();
	}

	[[nodiscard]] iterator lower_bound(const key_type& key) {
		// Find the first element not less than key
		return iterator(this->_find_lower_bound(key).bound);
	}

	[[nodiscard]] const_iterator lower_bound(const key_type& key) const {
		// Find the first element not less than key
		return const_iterator(this->_find_lower_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] iterator lower_bound(const KeyT& key) {
		// Find the first element not less than key by equivalent comparison
		return iterator(this->_find_lower_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] const_iterator lower_bound(const KeyT& key) const {
		// Find the first element not less than key equivalent comparison
		return const_iterator(this->_find_lower_bound(key).bound);
	}

	[[nodiscard]] iterator upper_bound(const key_type& key) {
		// Find the first element greater than key
		return iterator(this->_find_upper_bound(key).bound);
	}

	[[nodiscard]] const_iterator upper_bound(const key_type& key) const {
		// Find the first element greater than key
		return const_iterator(this->_find_upper_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] iterator upper_bound(const KeyT& key) {
		// Find the first element greater than key equivalent comparison
		return iterator(this->_find_upper_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] const_iterator upper_bound(const KeyT& key) const {
		// Find the first element greater than key equivalent comparison
		return const_iterator(this->_find_upper_bound(key).bound);
	}

	[[nodiscard]] std::pair<iterator, iterator> equal_range(const key_type& key) {
		// Find the range of elements matching key
		const auto result = this->_equal_range(key);
		return { iterator(result.first), iterator(result.second) };
	}

	[[nodiscard]] std::pair<const_iterator, const_iterator> equal_range(const key_type& key) const {
		// Find the range of elements matching key
		const auto result = this->_equal_range(key);
		return { const_iterator(result.first), const_iterator(result.second) };
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] std::pair<iterator, iterator> equal_range(const KeyT& key) {
		// Find the range of elements equivalent to key
		const auto result = this->_equal_range(key);
		return { iterator(result.first), iterator(result.second) };
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] std::pair<const_iterator, const_iterator> equal_range(const KeyT& key) const {
		// Find the range of elements equivalent to key
		const auto result = this->_equal_range(key);
		return { const_iterator(result.first), const_iterator(result.second) };
	}

	node_handle extract(const_iterator where) {
		// Extract node at where, return its node_handle
		return node_handle::_make(_data.extract(where));
	}

	node_handle extract(const key_type& key) {
		// Extract node with key, return its node_handle
		const auto where = this->find(key);
		if (where == this->end()) {
			return node_handle{};
		}
		return this->extract(where);
	}

	template<class, template<class...> class>
	friend class _BSTree;

	template<class OtherTraits, template<class...> class OtherVal>
		requires std::same_as<_NodeType, typename OtherTraits::node_type>
	void merge(_BSTree<OtherTraits, OtherVal>& other) {
		// Merge with other
		if constexpr (std::is_same_v<_BSTree, _BSTree<OtherTraits, OtherVal>>) {
			if (this == std::addressof(other)) {
				return;
			}
		}

		auto first = other.begin();
		while (!first.get_node()->isNil) {
			const _NodePointer currNode = first.get_node();
			++first; // Important: increment iterator before extraction

			const auto& key = Traits::key_from_node(currNode->value);

			_NodeFindResult<_NodePointer> result;
			if constexpr (_isMulti) {
				result = this->_find_upper_bound(key);
			}
			else {
				result = this->_find_lower_bound(key);
				if (this->_is_lower_bound_duplicate(result.bound, key)) {
					continue;
				}
			}

			this->_check_max_size();
			// Extract from other and reset links
			const auto extracted	= other._data.extract(const_iterator(currNode));
			extracted->left			= _data.head;
			extracted->right		= _data.head;
			// Insert back into *this
			_data.insert(result.location, extracted); // Handle extracted->parent
		}
	}

	template<class OtherTraits, template<class...> class OtherVal>
		requires std::same_as<_NodeType, typename OtherTraits::node_type>
	void merge(_BSTree<OtherTraits, OtherVal>&& other) {
		// Merge with other
		this->merge(other);
	}

protected:
	template<_CopyStrategy _strat>
	_NodePointer _copy_node(_NodePointer node) {
		// Construct new node by copying or moving node->value
		if constexpr (_strat == _CopyStrategy::Copy) {
			const auto& val = node->value;
			return _data.copy_node(node, val);
		}
		else {
			auto& val = node->value;
			if constexpr (_isMap) {
				return _data.copy_node(node,
					std::pair<const key_type&, typename value_type::second_type&&>(
					val.first, std::move(val.second)
				)
				);
			}
			else {
				return _data.copy_node(node, std::move(val));
			}
		}
	}

	template<_CopyStrategy _strat>
	_NodePointer _copy_subtree(_NodePointer oldRoot, _NodePointer where) {
		// Copy subtree at oldRoot into where recursively
		_NodePointer newRoot = _data.head;
		if (!oldRoot->isNil) {
			newRoot = this->_copy_node<_strat>(oldRoot);
			newRoot->parent = where;

			_SubtreeCopyGuard<_MyVal> guard(std::addressof(_data), newRoot);
			newRoot->left	= this->_copy_subtree<_strat>(oldRoot->left, newRoot);
			newRoot->right	= this->_copy_subtree<_strat>(oldRoot->right, newRoot);
			guard.release();
		}
		return newRoot;
	}

	template<_CopyStrategy _strat>
	void _copy(const _BSTree& other) {
		// Copy entire tree from other
		_data.head->parent = this->_copy_subtree<_strat>(other._data.head->parent, _data.head);
		_data.size = other._data.size;
		// Update leftmost and rightmost nodes
		if (_data.head->parent->isNil) { // Empty tree
			_data.head->left	= _data.head;
			_data.head->right	= _data.head;
		}
		else { // Non-empty tree, find min and max
			_data.head->left	= _MyVal::min(_data.head->parent);
			_data.head->right	= _MyVal::max(_data.head->parent);
		}
	}

	template<class KeyT>
	[[nodiscard]] bool _is_lower_bound_duplicate(_NodePointer bound, const KeyT& key) const {
		// Check if key is duplicate
		return !bound->isNil && !static_cast<bool>(_comp(key, Traits::key_from_node(bound->value)));
	}

	template<class KeyT>
	[[nodiscard]] _NodeFindResult<_NodePointer> _find_lower_bound(const KeyT& key) const {
		/*
			Find the smallest (or leftmost in-order) node that is not less than key (or does not satisfy _comp(node->value, key))

			Traverse the whole path downwards from root until head is reached.
			At each node, perform exactly 01 comparison using _comp::operator() on key and node value.

			Let N be the total number of nodes:
			Best case:		O(log(N))
			Worst case:		O(log(N))
			Average case:	O(log(N))
		*/
		_NodeFindResult<_NodePointer> result{ { _data.head->parent, _NodeChild::RIGHT }, _data.head };

		_NodePointer currNode = result.location.parent;
		while (!currNode->isNil) {
			result.location.parent = currNode;
			if (static_cast<bool>(_comp(Traits::key_from_node(currNode->value), key))) {
				result.location.child	= _NodeChild::RIGHT;
				currNode				= currNode->right;
			}
			else {
				result.location.child	= _NodeChild::LEFT;
				result.bound			= currNode;
				currNode				= currNode->left;
			}
		}
		return result;
	}

	template<class KeyT>
	[[nodiscard]] _NodeFindResult<_NodePointer> _find_upper_bound(const KeyT& key) const {
		// Find the smallest (or leftmost in-order) node that is strictly greater than key (or satisfies _comp(key, node value))
		_NodeFindResult<_NodePointer> result{ { _data.head->parent, _NodeChild::RIGHT }, _data.head };

		_NodePointer currNode = result.location.parent;
		while (!currNode->isNil) {
			result.location.parent = currNode;
			if (static_cast<bool>(_comp(key, Traits::key_from_node(currNode->value)))) {
				result.location.child	= _NodeChild::LEFT;
				result.bound			= currNode;
				currNode				= currNode->left;
			}
			else {
				result.location.child	= _NodeChild::RIGHT;
				currNode				= currNode->right;
			}
		}
		return result;
	}

	template<class KeyT>
	[[nodiscard]] _NodeFindHintResult<_NodePointer> _find_hint(_NodePointer hintNode, const KeyT& key) const {
		// Find node insert location using hintNode
		const _NodePointer head = _data.head;
		if constexpr (_isMulti) {
			if (hintNode->isNil) {
				// Insert at end if >= last element
				if (head->parent->isNil || !static_cast<bool>(_comp(key, Traits::key_from_node(head->right->value)))) {
					return { { head->right, _NodeChild::RIGHT }, false };
				}
				// hintNode is this->end(), it must be closer to the end of equivalent nodes
				return { this->_find_upper_bound(key).location, false };
			}

			if (hintNode == head->left) {
				// Insert at begin if <= first element
				if (!static_cast<bool>(_comp(Traits::key_from_node(hintNode->value), key))) {
					return { { hintNode, _NodeChild::LEFT }, false };
				}
				// hintNode is this->begin(), it must be closer to the beginning of equivalent nodes
				return { this->_find_lower_bound(key).location, false };
			}

			if (!static_cast<bool>(_comp(Traits::key_from_node(hintNode->value), key))) {
				// key <= *hintNode
				const _NodePointer prevNode = (--const_iterator(hintNode)).get_node();
				if (!static_cast<bool>(_comp(key, Traits::key_from_node(prevNode->value)))) {
					// key <= *hintNode and key >= *prevNode, insert here
					if (prevNode->right->isNil) {
						return { { prevNode, _NodeChild::RIGHT } , false };
					}
					else {
						return { { hintNode, _NodeChild::LEFT }, false };
					}
				}
				// key goes before *hintNode, hintNode must be closer to the end of equivalent nodes
				return { this->_find_upper_bound(key).location, false };
			}
			// key goes after *hintNode, hintNode must be closer to the beginning of equivalent nodes
			return { this->_find_lower_bound(key).location, false };
		}
		else {
			if (hintNode->isNil) { // Insert at end if > last element
				if (head->parent->isNil || static_cast<bool>(_comp(Traits::key_from_node(head->right->value), key))) {
					return { { head->right, _NodeChild::RIGHT }, false };
				}
			}
			else if (hintNode == head->left) { // Insert at begin if < first element
				if (static_cast<bool>(_comp(key, Traits::key_from_node(hintNode->value)))) {
					return { { hintNode, _NodeChild::LEFT }, false };
				}
			}
			else if (static_cast<bool>(_comp(key, Traits::key_from_node(hintNode->value)))) {
				// key < *hintNode
				const _NodePointer prevNode = (--const_iterator(hintNode)).get_node();
				if (static_cast<bool>(_comp(Traits::key_from_node(prevNode->value), key))) {
					// key < *hintNode and key > *prevNode, insert here
					if (prevNode->right->isNil) {
						return { { prevNode, _NodeChild::RIGHT } , false };
					}
					else {
						return { { hintNode, _NodeChild::LEFT }, false };
					}
				}
			}
			else if (static_cast<bool>(_comp(Traits::key_from_node(hintNode->value), key))) {
				// key > *hintNode
				const _NodePointer nextNode = (++const_iterator(hintNode)).get_node();
				if (nextNode->isNil || static_cast<bool>(_comp(key, Traits::key_from_node(nextNode->value)))) {
					// key > *hintNode and key < *nextNode, insert here
					if (hintNode->right->isNil) {
						return { { hintNode, _NodeChild::RIGHT }, false };
					}
					else {
						return { { nextNode, _NodeChild::LEFT }, false };
					}
				}
			}
			else { // Duplicate value, don't insert
				return { { hintNode, _NodeChild::LEFT, }, true };
			}
			// Incorrect hint, key is not in the proximity of *hintNode. Resort to the usual find method
			const auto result = this->_find_lower_bound(key);
			if (this->_is_lower_bound_duplicate(result.bound, key)) {
				return { { result.bound, _NodeChild::UNUSED }, true };
			}
			return { result.location, false };
		}
	}

	template<class KeyT>
	std::pair<_NodePointer, _NodePointer> _equal_range(const KeyT& key) const
		noexcept(
			compare::is_nothrow_compare<key_compare, key_type, KeyT> &&
			compare::is_nothrow_compare<key_compare, KeyT, key_type>
		)
	{
		// Find the range of nodes equivalent to key
		_NodePointer currNode	= _data.head->parent;
		_NodePointer lowNode	= _data.head; // end() if search fails
		_NodePointer highNode	= _data.head; // end() if search fails
		while (!currNode->isNil) {
			if (static_cast<bool>(_comp(Traits::key_from_node(currNode->value), key))) {
				currNode = currNode->right; // Descend right subtree
			}
			else { // currNode is not less than key, remember it
				if (highNode->isNil && static_cast<bool>(_comp(key, Traits::key_from_node(currNode->value)))) {
					highNode = currNode; // currNode is greater than key, remember it
				}

				lowNode		= currNode;
				currNode	= currNode->left; // Descend left subtree
			}
		}

		currNode = highNode->isNil ? _data.head->parent : highNode->left; // Continue searching for upper bound
		while (!currNode->isNil) {
			if (static_cast<bool>(_comp(key, Traits::key_from_node(currNode->value)))) { // currNode is greater than key, remember it
				highNode = currNode;
				currNode	= currNode->left; // Descend left subtree
			}
			else {
				currNode = currNode->right; // Descend right subtree
			}
		}
		return { lowNode, highNode };
	}

	template<class... Args>
	std::pair<_NodePointer, bool> _emplace(Args&&... args) {
		// Insert by perfectly forwarding args
		using key_extractor = typename Traits::template in_place_key_extractor<Args...>;

		_NodePointer newNode;
		_NodeFindResult<_NodePointer> result;
		if constexpr (!_isMulti && key_extractor::isExtractable) {
			// Extract key from args and use it for searching without constructing a potentially unused node
			const auto& key = key_extractor::extract(args...);

			result = this->_find_lower_bound(key);
			if (this->_is_lower_bound_duplicate(result.bound, key)) { // Constructing a temporary node would be wasted here
				return { result.bound, false };
			}

			this->_check_max_size();

			newNode = _BSTreeTempNodeGuard<_NodeType>(_data.head, std::forward<Args>(args)...).release();
		}
		else {
			_BSTreeTempNodeGuard<_NodeType> guard(_data.head, std::forward<Args>(args)...); // Create temporary node for initial search

			const auto& key = Traits::key_from_node(guard.node->value);
			if constexpr (_isMulti) {
				result = this->_find_upper_bound(key);
			}
			else {
				result = this->_find_lower_bound(key); // Find insert location
				if (this->_is_lower_bound_duplicate(result.bound, key)) { // Duplicate check
					return { result.bound, false };
				}
			}

			this->_check_max_size();

			newNode = guard.release(); // Safe to insert, release temp node, transfer ownership to *this
		}
		return { _data.insert(result.location, newNode), true };
	}

	template<class... Args>
	_NodePointer _emplace_hint(_NodePointer hintNode, Args&&... args) {
		// Insert by perfectly forwarding args with hint
		using key_extractor = typename Traits::template in_place_key_extractor<Args...>;

		_NodePointer newNode;
		_NodeFindHintResult<_NodePointer> result;
		if constexpr (!_isMulti && key_extractor::isExtractable) {
			result = this->_find_hint(hintNode, key_extractor::extract(args...));
			if (result.isDuplicate) {
				return result.location.parent;
			}

			this->_check_max_size();

			newNode = _BSTreeTempNodeGuard<_NodeType>(_data.head, std::forward<Args>(args)...).release();
		}
		else {
			_BSTreeTempNodeGuard<_NodeType> guard(_data.head, std::forward<Args>(args)...); // Create temporary node for initial search

			result = this->_find_hint(hintNode, Traits::key_from_node(guard.node->value));
			if constexpr (!_isMulti) {
				if (result.isDuplicate) {
					return result.location.parent;
				}
			}

			this->_check_max_size();

			newNode = guard.release();
		}
		return _data.insert(result.location, newNode);
	}

	_NodePointer _erase(const_iterator where) noexcept {
		// Erase element at where, return the next in-order node
		const auto next = (++const_iterator(where));
		_NodeType::free_node(_data.extract(where));
		return next.get_node();
	}

	_NodePointer _erase(const_iterator first, const_iterator last) noexcept {
		// Erase range [first, last)
		if (first == this->begin() && last == this->end()) { // Erase all elements
			this->clear();
			return last.get_node();
		}
		// Erase nodes one at a time
		while (first != last) {
			this->_erase(first++);
		}
		return last.get_node();
	}

	size_type _erase(const std::pair<_NodePointer, _NodePointer> where) noexcept {
		// Erase range [where.first, where.second)
		const auto first	= const_iterator(where.first);
		const auto last		= const_iterator(where.second);
		const auto count	= static_cast<size_type>(std::distance(first, last));
		this->_erase(first, last);
		return count;
	}

	template<class KeyT>
	[[nodiscard]] _NodePointer _find(const KeyT& key) const {
		// Find the first element equivalent to key
		const auto result = this->_find_lower_bound(key);
		if (this->_is_lower_bound_duplicate(result.bound, key)) {
			return result.bound;
		}
		return _data.head;
	}

	template<class Order>
	[[nodiscard]] _NodePointer _get_first_node() const noexcept {
		// Find the first node in traversal range for Order (InOrder, PreOrder, PostOrder)
		if constexpr (std::same_as<Order, traversal::InOrder<_MyVal>>) {
			return _data.head->left; // Optimized: Shortcut from sentinel to min node
		}
		else if constexpr (std::same_as<Order, traversal::PreOrder<_MyVal>>) {
			return _data.head->parent;
		}
		else if constexpr (std::same_as<Order, traversal::PostOrder<_MyVal>>) {
			/*
			Optimized:
			The path to the first post-order node follows left children until it reaches the leftmost node.
			Use the cached leftmost node to skip that path from the root.

			If it is a leaf, it is the first node.
			Otherwise, continue the post-order-first search in its right subtree, preferring a left child,
			then a right child, until reaching a leaf.
			The result need not be that subtree's min.
			*/
			return _MyVal::postorder_first(_data.head->left);
		}
		else {
			static_assert(false, "Expected one of the three DFS traversal orders! [InOrder, PreOrder, PostOrder]");
		}
	}

	template<class Iter>
	[[nodiscard]] Iter _make_begin() const
		noexcept(!std::same_as<typename Iter::traversal_order, traversal::LevelOrder<_MyVal>>)
	{
		if constexpr (std::same_as<typename Iter::traversal_order, traversal::LevelOrder<_MyVal>>) {
			return Iter(_data.get_bfs_cache(), 0);
		}
		else {
			return Iter(this->_get_first_node<typename Iter::traversal_order>());
		}
	}

	template<class Iter>
	[[nodiscard]] Iter _make_end() const
		noexcept(!std::same_as<typename Iter::traversal_order, traversal::LevelOrder<_MyVal>>)
	{
		if constexpr (std::same_as<typename Iter::traversal_order, traversal::LevelOrder<_MyVal>>) {
			const auto cache = _data.get_bfs_cache();
			return Iter(cache, cache->nodes.size());
		}
		else {
			return Iter(_data.head);
		}
	}

	template<class Iter, class ConstIter>
	[[nodiscard]] auto _make_view_base(_NodePointer root) const {
		// Create a view of the entire tree or subtree at root
		using Order = typename Iter::traversal_order;

		if constexpr (std::same_as<Order, traversal::LevelOrder<_MyVal>>) {
			using CacheType = typename _MyVal::bfs_cache;
			// View of the entire tree borrows the tree's cache.
			if (root == _data.head->parent) {
				const auto cache = _data.get_bfs_cache();
				return BfsTreeView<Iter, ConstIter, CacheType>(
					Iter(cache, 0),
					Iter(cache, 0),
					Iter(cache, cache->nodes.size()),
					nullptr
				);
			}
			// View of subtree owns its sequence and retains the source head sentinel.
			std::shared_ptr<const CacheType> cache = _data.build_bfs_cache(root);
			return BfsTreeView<Iter, ConstIter, CacheType>(
				Iter(cache.get(), 0),
				Iter(cache.get(), 0),
				Iter(cache.get(), cache->nodes.size()),
				std::move(cache)
			);
		}
		else {
			if (root->isNil) { // Empty view
				return TreeView<Iter, ConstIter>(
					Iter(root),
					Iter(_data.head),
					Iter(_data.head)
				);
			}

			if (root->parent->isNil) { // View of the entire tree
				return TreeView<Iter, ConstIter>(
					Iter(root),
					Iter(this->_get_first_node<Order>()),
					Iter(_data.head)
				);
			}
			// View of subtree at root
			const _NodePointer first	= Order::first(root);
			const _NodePointer last		= Order::last(root);
			return TreeView<Iter, ConstIter>(
				Iter(root),
				Iter(first),
				Iter(Order::next(last))
			);
		}
	}

	template<template<class> class Order>
	[[nodiscard]] auto _make_view(_NodePointer root) {
		// Create a view of the entire tree or subtree at root
		return this->_make_view_base<iterator_for<Order>, const_iterator_for<Order>>(root);
	}

	template<template<class> class Order>
	[[nodiscard]] auto _make_view(_NodePointer root) const {
		// Create a view of the entire tree or subtree at root
		return this->_make_view_base<const_iterator_for<Order>, const_iterator_for<Order>>(root);
	}

	void _check_max_size() const {
		if (_data.size >= this->max_size()) {
			this->_length_error();
		}
	}

	[[noreturn]] static void _length_error() {
		throw std::length_error("Max size exceeded!");
	}

protected:
	_MyVal		_data;
	key_compare	_comp; // Key comparator for keeping order
};
#endif // TREE_CORE_H
