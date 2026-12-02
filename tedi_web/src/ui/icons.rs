//! The design's icon set (16px, lucide-derived), drawn in `currentColor`.

use dioxus::prelude::*;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Glyph {
	ChevronDown,
	ChevronRight,
	Plus,
	X,
	Star,
	Pencil,
	Grip,
	Search,
	Board,
	Pr,
	Issue,
	Alert,
	Link,
	Fork,
	Publish,
	Users,
	User,
	Scope,
	View,
	Workspace,
	History,
	Command,
	Menu,
	More,
	Check,
	Maximize,
	Blocker,
	Share,
	Sync,
	Revert,
	Lock,
	Fields,
	Sort,
	Group,
	Sprint,
	Save,
	Split,
	Eye,
	Help,
	Heading,
	Bold,
	Italic,
	Quote,
	Code,
	Bullets,
	Numbers,
	Tasks,
}
impl Glyph {
	fn paths(self) -> &'static str {
		match self {
			Glyph::ChevronDown => r#"<path d="M4 6L8 10L12 6" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::ChevronRight => r#"<path d="M6 12L10 8L6 4" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Plus =>
				r#"<path d="M3.33334 8H12.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 3.33334V12.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::X =>
				r#"<path d="M12 4L4 12" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M4 4L12 12" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Star =>
				r#"<path d="M8 1.33334L10.06 5.50668L14.6667 6.18001L11.3333 9.42668L12.12 14.0133L8 11.8467L3.88 14.0133L4.66666 9.42668L1.33333 6.18001L5.93999 5.50668L8 1.33334Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Pencil =>
				r#"<path d="M11.3333 2.00001C11.5031 1.79936 11.7131 1.63605 11.95 1.52046C12.1869 1.40488 12.4454 1.33956 12.7091 1.32868C12.9728 1.3178 13.2359 1.36159 13.4816 1.45727C13.7273 1.55294 13.9502 1.69839 14.1362 1.88435C14.3222 2.07032 14.4671 2.29272 14.5617 2.53737C14.6563 2.78202 14.6985 3.04356 14.6857 3.30533C14.6729 3.56709 14.6053 3.82333 14.4873 4.05772C14.3692 4.29211 14.2032 4.4995 14 4.66667L5 13.6667L1.33333 14.6667L2.33333 11L11.3333 2.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Grip =>
				r#"<path d="M6.66666 3.33332C6.66666 3.70151 6.36818 3.99999 5.99999 3.99999C5.63181 3.99999 5.33333 3.70151 5.33333 3.33332C5.33333 2.96513 5.63181 2.66666 5.99999 2.66666C6.36818 2.66666 6.66666 2.96513 6.66666 3.33332Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6.66666 8.00001C6.66666 8.3682 6.36818 8.66668 5.99999 8.66668C5.63181 8.66668 5.33333 8.3682 5.33333 8.00001C5.33333 7.63182 5.63181 7.33334 5.99999 7.33334C6.36818 7.33334 6.66666 7.63182 6.66666 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6.66666 12.6667C6.66666 13.0349 6.36818 13.3333 5.99999 13.3333C5.63181 13.3333 5.33333 13.0349 5.33333 12.6667C5.33333 12.2985 5.63181 12 5.99999 12C6.36818 12 6.66666 12.2985 6.66666 12.6667Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.6667 3.33332C10.6667 3.70151 10.3682 3.99999 9.99999 3.99999C9.63181 3.99999 9.33333 3.70151 9.33333 3.33332C9.33333 2.96513 9.63181 2.66666 9.99999 2.66666C10.3682 2.66666 10.6667 2.96513 10.6667 3.33332Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.6667 8.00001C10.6667 8.3682 10.3682 8.66668 9.99999 8.66668C9.63181 8.66668 9.33333 8.3682 9.33333 8.00001C9.33333 7.63182 9.63181 7.33334 9.99999 7.33334C10.3682 7.33334 10.6667 7.63182 10.6667 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.6667 12.6667C10.6667 13.0349 10.3682 13.3333 9.99999 13.3333C9.63181 13.3333 9.33333 13.0349 9.33333 12.6667C9.33333 12.2985 9.63181 12 9.99999 12C10.3682 12 10.6667 12.2985 10.6667 12.6667Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Search =>
				r#"<path d="M12.6667 7.33333C12.6667 10.2789 10.2789 12.6667 7.33333 12.6667C4.38781 12.6667 2 10.2789 2 7.33333C2 4.38781 4.38781 2 7.33333 2C10.2789 2 12.6667 4.38781 12.6667 7.33333Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14 14L11.1333 11.1333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Board =>
				r#"<path d="M4 3.33334V10.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 3.33334V7.33334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M12 3.33334V12.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Pr =>
				r#"<path d="M14 12C14 13.1046 13.1046 14 12 14C10.8954 14 10 13.1046 10 12C10 10.8954 10.8954 10 12 10C13.1046 10 14 10.8954 14 12Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6 4C6 5.10457 5.10457 6 4 6C2.89543 6 2 5.10457 2 4C2 2.89543 2.89543 2 4 2C5.10457 2 6 2.89543 6 4Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8.66666 4H10.6667C11.0203 4 11.3594 4.14048 11.6095 4.39052C11.8595 4.64057 12 4.97971 12 5.33333V10" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M4 6V14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Issue =>
				r#"<path d="M14.6667 8.00001C14.6667 11.6819 11.6819 14.6667 8.00001 14.6667C4.31811 14.6667 1.33334 11.6819 1.33334 8.00001C1.33334 4.31811 4.31811 1.33334 8.00001 1.33334C11.6819 1.33334 14.6667 4.31811 14.6667 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8.66668 8.00001C8.66668 8.3682 8.3682 8.66668 8.00001 8.66668C7.63182 8.66668 7.33334 8.3682 7.33334 8.00001C7.33334 7.63182 7.63182 7.33334 8.00001 7.33334C8.3682 7.33334 8.66668 7.63182 8.66668 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Alert =>
				r#"<path d="M14.4867 12L9.15335 2.66665C9.03706 2.46146 8.86842 2.29078 8.66463 2.17203C8.46084 2.05329 8.22921 1.99072 7.99335 1.99072C7.75749 1.99072 7.52585 2.05329 7.32206 2.17203C7.11828 2.29078 6.94964 2.46146 6.83335 2.66665L1.50001 12C1.38247 12.2036 1.32083 12.4346 1.32135 12.6697C1.32187 12.9047 1.38453 13.1355 1.50298 13.3385C1.62142 13.5416 1.79145 13.7097 1.99581 13.8259C2.20018 13.942 2.43162 14.0021 2.66668 14H13.3333C13.5673 13.9997 13.797 13.938 13.9995 13.8208C14.202 13.7037 14.3702 13.5354 14.487 13.3327C14.6039 13.1301 14.6654 12.9002 14.6653 12.6663C14.6653 12.4324 14.6036 12.2026 14.4867 12Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 6V8.66667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 11.3333H8.00667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Link =>
				r#"<path d="M6.66666 8.66666C6.95296 9.04942 7.31823 9.36612 7.73769 9.59529C8.15715 9.82446 8.62099 9.96074 9.09776 9.99489C9.57452 10.029 10.053 9.96024 10.5009 9.79319C10.9487 9.62613 11.3554 9.36471 11.6933 9.02666L13.6933 7.02666C14.3005 6.39799 14.6365 5.55598 14.6289 4.68199C14.6213 3.808 14.2707 2.97196 13.6527 2.35394C13.0347 1.73591 12.1986 1.38535 11.3247 1.37775C10.4507 1.37016 9.60866 1.70614 8.97999 2.31333L7.83332 3.45333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M9.33334 7.33332C9.04704 6.95057 8.68177 6.63387 8.26231 6.40469C7.84285 6.17552 7.37901 6.03924 6.90224 6.0051C6.42548 5.97095 5.94695 6.03974 5.49911 6.2068C5.05128 6.37386 4.6446 6.63527 4.30668 6.97332L2.30668 8.97332C1.69948 9.60199 1.3635 10.444 1.3711 11.318C1.37869 12.192 1.72926 13.028 2.34728 13.646C2.96531 14.2641 3.80135 14.6146 4.67534 14.6222C5.54933 14.6298 6.39134 14.2938 7.02001 13.6867L8.16001 12.5467" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Fork =>
				r#"<path d="M10 12C10 13.1046 9.10457 14 8 14C6.89543 14 6 13.1046 6 12C6 10.8954 6.89543 10 8 10C9.10457 10 10 10.8954 10 12Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6 4C6 5.10457 5.10457 6 4 6C2.89543 6 2 5.10457 2 4C2 2.89543 2.89543 2 4 2C5.10457 2 6 2.89543 6 4Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14 4C14 5.10457 13.1046 6 12 6C10.8954 6 10 5.10457 10 4C10 2.89543 10.8954 2 12 2C13.1046 2 14 2.89543 14 4Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M12 6V7.33333C12 7.73333 11.7333 8 11.3333 8H4.66667C4.26667 8 4 7.73333 4 7.33333V6" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 8V10" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Publish =>
				r#"<path d="M14 10V12.6667C14 13.0203 13.8595 13.3594 13.6095 13.6095C13.3594 13.8595 13.0203 14 12.6667 14H3.33333C2.97971 14 2.64057 13.8595 2.39052 13.6095C2.14048 13.3594 2 13.0203 2 12.6667V10" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M11.3334 5.33333L8.00002 2L4.66669 5.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 2V10" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Users =>
				r#"<path d="M10.6666 14V12.6667C10.6666 11.9594 10.3857 11.2811 9.8856 10.781C9.3855 10.281 8.70722 10 7.99998 10H3.99998C3.29274 10 2.61446 10.281 2.11436 10.781C1.61426 11.2811 1.33331 11.9594 1.33331 12.6667V14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8.66665 4.66667C8.66665 6.13943 7.47274 7.33333 5.99998 7.33333C4.52722 7.33333 3.33331 6.13943 3.33331 4.66667C3.33331 3.19391 4.52722 2 5.99998 2C7.47274 2 8.66665 3.19391 8.66665 4.66667Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14.6667 14V12.6667C14.6662 12.0758 14.4696 11.5019 14.1076 11.0349C13.7456 10.5679 13.2388 10.2344 12.6667 10.0867" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.6667 2.08667C11.2403 2.23354 11.7487 2.56714 12.1118 3.03488C12.4748 3.50262 12.6719 4.07789 12.6719 4.67C12.6719 5.26212 12.4748 5.83739 12.1118 6.30513C11.7487 6.77287 11.2403 7.10647 10.6667 7.25334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::User =>
				r#"<path d="M12.6666 14V12.6667C12.6666 11.9594 12.3857 11.2811 11.8856 10.781C11.3855 10.281 10.7072 10 9.99998 10H5.99998C5.29274 10 4.61446 10.281 4.11436 10.781C3.61426 11.2811 3.33331 11.9594 3.33331 12.6667V14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.6666 4.66667C10.6666 6.13943 9.47274 7.33333 7.99998 7.33333C6.52722 7.33333 5.33331 6.13943 5.33331 4.66667C5.33331 3.19391 6.52722 2 7.99998 2C9.47274 2 10.6666 3.19391 10.6666 4.66667Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Scope =>
				r#"<path d="M13.3333 13.3333C13.6869 13.3333 14.0261 13.1929 14.2761 12.9428C14.5262 12.6928 14.6666 12.3536 14.6666 12V5.33333C14.6666 4.97971 14.5262 4.64057 14.2761 4.39052C14.0261 4.14048 13.6869 4 13.3333 4H8.06665C7.84366 4.00219 7.62368 3.94841 7.42685 3.84359C7.23002 3.73877 7.06262 3.58625 6.93998 3.4L6.39998 2.6C6.27857 2.41565 6.1133 2.26432 5.91898 2.1596C5.72466 2.05488 5.50739 2.00004 5.28665 2H2.66665C2.31302 2 1.97389 2.14048 1.72384 2.39052C1.47379 2.64057 1.33331 2.97971 1.33331 3.33333V12C1.33331 12.3536 1.47379 12.6928 1.72384 12.9428C1.97389 13.1929 2.31302 13.3333 2.66665 13.3333H13.3333Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::View =>
				r#"<path d="M14.6666 2H1.33331L6.66665 8.30667V12.6667L9.33331 14V8.30667L14.6666 2Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Workspace =>
				r#"<path d="M2.66667 2H6C6.36819 2 6.66667 2.29848 6.66667 2.66667V7.33333C6.66667 7.70152 6.36819 8 6 8H2.66667C2.29848 8 2 7.70152 2 7.33333V2.66667C2 2.29848 2.29848 2 2.66667 2Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M9.99998 2H13.3333C13.7015 2 14 2.29848 14 2.66667V4.66667C14 5.03486 13.7015 5.33333 13.3333 5.33333H9.99998C9.63179 5.33333 9.33331 5.03486 9.33331 4.66667V2.66667C9.33331 2.29848 9.63179 2 9.99998 2Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M9.99998 8H13.3333C13.7015 8 14 8.29848 14 8.66667V13.3333C14 13.7015 13.7015 14 13.3333 14H9.99998C9.63179 14 9.33331 13.7015 9.33331 13.3333V8.66667C9.33331 8.29848 9.63179 8 9.99998 8Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2.66667 10.6667H6C6.36819 10.6667 6.66667 10.9651 6.66667 11.3333V13.3333C6.66667 13.7015 6.36819 14 6 14H2.66667C2.29848 14 2 13.7015 2 13.3333V11.3333C2 10.9651 2.29848 10.6667 2.66667 10.6667Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::History =>
				r#"<path d="M2 8C2 9.18669 2.35189 10.3467 3.01118 11.3334C3.67047 12.3201 4.60754 13.0892 5.7039 13.5433C6.80026 13.9974 8.00666 14.1162 9.17054 13.8847C10.3344 13.6532 11.4035 13.0818 12.2426 12.2426C13.0818 11.4035 13.6532 10.3344 13.8847 9.17054C14.1162 8.00666 13.9974 6.80026 13.5433 5.7039C13.0892 4.60754 12.3201 3.67047 11.3334 3.01118C10.3467 2.35189 9.18669 2 8 2C6.32263 2.00631 4.71265 2.66082 3.50667 3.82667L2 5.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2 2V5.33333H5.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 4.66666V7.99999L10.6667 9.33332" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Command =>
				r#"<path d="M10 4V12C10 12.3956 10.1173 12.7822 10.3371 13.1111C10.5568 13.44 10.8692 13.6964 11.2346 13.8478C11.6001 13.9991 12.0022 14.0387 12.3902 13.9616C12.7781 13.8844 13.1345 13.6939 13.4142 13.4142C13.6939 13.1345 13.8844 12.7781 13.9616 12.3902C14.0387 12.0022 13.9991 11.6001 13.8478 11.2346C13.6964 10.8692 13.44 10.5568 13.1111 10.3371C12.7822 10.1173 12.3956 10 12 10H4C3.60444 10 3.21776 10.1173 2.88886 10.3371C2.55996 10.5568 2.30362 10.8692 2.15224 11.2346C2.00087 11.6001 1.96126 12.0022 2.03843 12.3902C2.1156 12.7781 2.30608 13.1345 2.58579 13.4142C2.86549 13.6939 3.22186 13.8844 3.60982 13.9616C3.99778 14.0387 4.39992 13.9991 4.76537 13.8478C5.13082 13.6964 5.44318 13.44 5.66294 13.1111C5.8827 12.7822 6 12.3956 6 12V4C6 3.60444 5.8827 3.21776 5.66294 2.88886C5.44318 2.55996 5.13082 2.30362 4.76537 2.15224C4.39992 2.00087 3.99778 1.96126 3.60982 2.03843C3.22186 2.1156 2.86549 2.30608 2.58579 2.58579C2.30608 2.86549 2.1156 3.22186 2.03843 3.60982C1.96126 3.99778 2.00087 4.39992 2.15224 4.76537C2.30362 5.13082 2.55996 5.44318 2.88886 5.66294C3.21776 5.8827 3.60444 6 4 6H12C12.3956 6 12.7822 5.8827 13.1111 5.66294C13.44 5.44318 13.6964 5.13082 13.8478 4.76537C13.9991 4.39992 14.0387 3.99778 13.9616 3.60982C13.8844 3.22186 13.6939 2.86549 13.4142 2.58579C13.1345 2.30608 12.7781 2.1156 12.3902 2.03843C12.0022 1.96126 11.6001 2.00087 11.2346 2.15224C10.8692 2.30362 10.5568 2.55996 10.3371 2.88886C10.1173 3.21776 10 3.60444 10 4Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Menu =>
				r#"<path d="M2.66669 8H13.3334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2.66669 4H13.3334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2.66669 12H13.3334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::More =>
				r#"<path d="M8.66665 8.00001C8.66665 8.3682 8.36817 8.66668 7.99998 8.66668C7.63179 8.66668 7.33331 8.3682 7.33331 8.00001C7.33331 7.63182 7.63179 7.33334 7.99998 7.33334C8.36817 7.33334 8.66665 7.63182 8.66665 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M13.3333 8.00001C13.3333 8.3682 13.0349 8.66668 12.6667 8.66668C12.2985 8.66668 12 8.3682 12 8.00001C12 7.63182 12.2985 7.33334 12.6667 7.33334C13.0349 7.33334 13.3333 7.63182 13.3333 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M4.00002 8.00001C4.00002 8.3682 3.70154 8.66668 3.33335 8.66668C2.96516 8.66668 2.66669 8.3682 2.66669 8.00001C2.66669 7.63182 2.96516 7.33334 3.33335 7.33334C3.70154 7.33334 4.00002 7.63182 4.00002 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Check => r#"<path d="M13.3334 4L6.00002 11.3333L2.66669 8" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Maximize =>
				r#"<path d="M10 2H14V6" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6 14H2V10" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14 2L9.33331 6.66667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2 14L6.66667 9.33334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Blocker =>
				r#"<path d="M14.6666 8.00001C14.6666 11.6819 11.6819 14.6667 7.99998 14.6667C4.31808 14.6667 1.33331 11.6819 1.33331 8.00001C1.33331 4.31811 4.31808 1.33334 7.99998 1.33334C11.6819 1.33334 14.6666 4.31811 14.6666 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M3.26666 3.26666L12.7333 12.7333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Share =>
				r#"<path d="M14 3.33334C14 4.43791 13.1046 5.33334 12 5.33334C10.8954 5.33334 10 4.43791 10 3.33334C10 2.22877 10.8954 1.33334 12 1.33334C13.1046 1.33334 14 2.22877 14 3.33334Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6 8C6 9.10457 5.10457 10 4 10C2.89543 10 2 9.10457 2 8C2 6.89543 2.89543 6 4 6C5.10457 6 6 6.89543 6 8Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14 12.6667C14 13.7712 13.1046 14.6667 12 14.6667C10.8954 14.6667 10 13.7712 10 12.6667C10 11.5621 10.8954 10.6667 12 10.6667C13.1046 10.6667 14 11.5621 14 12.6667Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M5.72668 9.00665L10.28 11.66" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.2734 4.34L5.72668 6.99333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Sync =>
				r#"<path d="M2 8C2 6.4087 2.63214 4.88258 3.75736 3.75736C4.88258 2.63214 6.4087 2 8 2C9.67737 2.00631 11.2874 2.66082 12.4933 3.82667L14 5.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14 2V5.33333H10.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14 8C14 9.5913 13.3679 11.1174 12.2426 12.2426C11.1174 13.3679 9.5913 14 8 14C6.32263 13.9937 4.71265 13.3392 3.50667 12.1733L2 10.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M5.33333 10.6667H2V14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Revert =>
				r#"<path d="M2 8C2 9.18669 2.35189 10.3467 3.01118 11.3334C3.67047 12.3201 4.60754 13.0892 5.7039 13.5433C6.80026 13.9974 8.00666 14.1162 9.17054 13.8847C10.3344 13.6532 11.4035 13.0818 12.2426 12.2426C13.0818 11.4035 13.6532 10.3344 13.8847 9.17054C14.1162 8.00666 13.9974 6.80026 13.5433 5.7039C13.0892 4.60754 12.3201 3.67047 11.3334 3.01118C10.3467 2.35189 9.18669 2 8 2C6.32263 2.00631 4.71265 2.66082 3.50667 3.82667L2 5.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2 2V5.33333H5.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Lock =>
				r#"<path d="M3.33333 7.33334H12.6667C13.403 7.33334 14 7.9303 14 8.66668V13.3333C14 14.0697 13.403 14.6667 12.6667 14.6667H3.33333C2.59695 14.6667 2 14.0697 2 13.3333V8.66668C2 7.9303 2.59695 7.33334 3.33333 7.33334Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M4.66666 7.33334V4.66668C4.66666 3.78262 5.01785 2.93478 5.64297 2.30965C6.2681 1.68453 7.11594 1.33334 8 1.33334C8.88405 1.33334 9.7319 1.68453 10.357 2.30965C10.9821 2.93478 11.3333 3.78262 11.3333 4.66668V7.33334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Fields =>
				r#"<path d="M2.66666 14V9.33334" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2.66666 6.66667V2" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 14V8" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 5.33333V2" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M13.3333 14V10.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M13.3333 8V2" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M1.33334 9.33334H4" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6.66666 5.33334H9.33333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M12 10.6667H14.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Sort =>
				r#"<path d="M14 10.6667L11.3333 13.3333L8.66667 10.6667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M11.3333 13.3333V2.66666" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2 5.33332L4.66667 2.66666L7.33333 5.33332" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M4.66667 2.66666V13.3333" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Group =>
				r#"<path d="M8.55333 1.45334C8.37962 1.3741 8.19092 1.3331 8 1.3331C7.80907 1.3331 7.62037 1.3741 7.44666 1.45334L1.73333 4.05334C1.61503 4.1055 1.51445 4.19094 1.44384 4.29924C1.37323 4.40755 1.33563 4.53405 1.33563 4.66334C1.33563 4.79263 1.37323 4.91913 1.44384 5.02743C1.51445 5.13574 1.61503 5.22117 1.73333 5.27334L7.45333 7.88C7.62704 7.95924 7.81574 8.00024 8.00666 8.00024C8.19759 8.00024 8.38629 7.95924 8.56 7.88L14.28 5.28C14.3983 5.22784 14.4989 5.14241 14.5695 5.0341C14.6401 4.92579 14.6777 4.79929 14.6777 4.67C14.6777 4.54071 14.6401 4.41421 14.5695 4.30591C14.4989 4.1976 14.3983 4.11217 14.28 4.06L8.55333 1.45334Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14.6667 11.7667L8.55333 14.54C8.37962 14.6192 8.19092 14.6602 8 14.6602C7.80907 14.6602 7.62037 14.6192 7.44666 14.54L1.33333 11.7667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M14.6667 8.43332L8.55333 11.2067C8.37962 11.2859 8.19092 11.3269 8 11.3269C7.80907 11.3269 7.62037 11.2859 7.44666 11.2067L1.33333 8.43332" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Sprint =>
				r#"<path d="M3.33333 2.66666H12.6667C13.403 2.66666 14 3.26361 14 3.99999V13.3333C14 14.0697 13.403 14.6667 12.6667 14.6667H3.33333C2.59695 14.6667 2 14.0697 2 13.3333V3.99999C2 3.26361 2.59695 2.66666 3.33333 2.66666Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10.6667 1.33334V4.00001" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M5.33333 1.33334V4.00001" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M2 6.66666H14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Save =>
				r#"<path d="M10.1333 2C10.485 2.00501 10.8205 2.14878 11.0667 2.4L13.6 4.93333C13.8512 5.17951 13.995 5.51497 14 5.86667V12.6667C14 13.0203 13.8595 13.3594 13.6095 13.6095C13.3594 13.8595 13.0203 14 12.6667 14H3.33333C2.97971 14 2.64057 13.8595 2.39052 13.6095C2.14048 13.3594 2 13.0203 2 12.6667V3.33333C2 2.97971 2.14048 2.64057 2.39052 2.39052C2.64057 2.14048 2.97971 2 3.33333 2H10.1333Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M11.3333 14V9.33332C11.3333 9.15651 11.2631 8.98694 11.1381 8.86192C11.0131 8.73689 10.8435 8.66666 10.6667 8.66666H5.33334C5.15653 8.66666 4.98696 8.73689 4.86193 8.86192C4.73691 8.98694 4.66667 9.15651 4.66667 9.33332V14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M4.66667 2V4.66667C4.66667 4.84348 4.73691 5.01305 4.86193 5.13807C4.98696 5.2631 5.15653 5.33333 5.33334 5.33333H10" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Split =>
				r#"<path d="M3.33333 2H12.6667C13.403 2 14 2.59695 14 3.33333V12.6667C14 13.403 13.403 14 12.6667 14H3.33333C2.59695 14 2 13.403 2 12.6667V3.33333C2 2.59695 2.59695 2 3.33333 2Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 2V14" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Eye =>
				r#"<path d="M1.37334 8.23332C1.31712 8.08285 1.31712 7.91713 1.37334 7.76665C1.91406 6.45374 2.8326 5.33104 4.0124 4.54099C5.19221 3.75094 6.58011 3.32916 8.00001 3.32916C9.41991 3.32916 10.8078 3.75094 11.9876 4.54099C13.1674 5.33104 14.086 6.45374 14.6267 7.76665C14.6829 7.91713 14.6829 8.08285 14.6267 8.23332C14.086 9.54623 13.1674 10.6689 11.9876 11.459C10.8078 12.249 9.41991 12.6708 8.00001 12.6708C6.58011 12.6708 5.19221 12.249 4.0124 11.459C2.8326 10.6689 1.91406 9.54623 1.37334 8.23332Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M10 8C10 9.10457 9.10457 10 8 10C6.89543 10 6 9.10457 6 8C6 6.89543 6.89543 6 8 6C9.10457 6 10 6.89543 10 8Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Help =>
				r#"<path d="M14.6667 8.00001C14.6667 11.6819 11.6819 14.6667 8.00001 14.6667C4.31811 14.6667 1.33334 11.6819 1.33334 8.00001C1.33334 4.31811 4.31811 1.33334 8.00001 1.33334C11.6819 1.33334 14.6667 4.31811 14.6667 8.00001Z" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M6.06 6.00001C6.21673 5.55446 6.5261 5.17875 6.9333 4.93944C7.3405 4.70012 7.81926 4.61264 8.28478 4.69249C8.7503 4.77234 9.17254 5.01436 9.47672 5.3757C9.78089 5.73703 9.94737 6.19436 9.94666 6.66668C9.94666 8.00001 7.94666 8.66668 7.94666 8.66668" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/><path d="M8 11.3333H8.00667" stroke-width="1.33333" stroke-linecap="round" stroke-linejoin="round" stroke="currentColor"/>"#,
			Glyph::Heading =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M6 12h12"/><path d="M6 20V4"/><path d="M18 20V4"/></g>"#,
			Glyph::Bold =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M6 12h9a4 4 0 0 1 0 8H7a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1h7a4 4 0 0 1 0 8"/></g>"#,
			Glyph::Italic =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M19 4h-9"/><path d="M14 20H5"/><path d="M15 4 9 20"/></g>"#,
			Glyph::Quote =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M17 6H3"/><path d="M21 12H8"/><path d="M21 18H8"/><path d="M3 12v6"/></g>"#,
			Glyph::Code =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="m16 18 6-6-6-6"/><path d="m8 6-6 6 6 6"/></g>"#,
			Glyph::Bullets =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M3 12h.01"/><path d="M3 18h.01"/><path d="M3 6h.01"/><path d="M8 12h13"/><path d="M8 18h13"/><path d="M8 6h13"/></g>"#,
			Glyph::Numbers =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M10 12h11"/><path d="M10 18h11"/><path d="M10 6h11"/><path d="M4 10h2"/><path d="M4 6h1v4"/><path d="M6 18H4c0-1 2-2 2-3s-1-1.5-2-1"/></g>"#,
			Glyph::Tasks =>
				r#"<g transform="scale(0.666667)" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><rect x="3" y="5" width="6" height="6" rx="1"/><path d="m3 17 2 2 4-4"/><path d="M13 6h8"/><path d="M13 12h8"/><path d="M13 18h8"/></g>"#,
		}
	}
}

#[component]
pub(super) fn Icon(glyph: Glyph, #[props(default = "size-4 shrink-0".to_string())] class: String) -> Element {
	rsx! {
		svg { class, view_box: "0 0 16 16", fill: "none", "aria-hidden": "true", dangerous_inner_html: glyph.paths() }
	}
}
